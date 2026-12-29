meter_response <- function(text, n, tool_name = NULL, args = list()) {
  list(text = text, finish_reason = if (is.null(tool_name)) "stop" else "tool_calls",
       usage = list(prompt_tokens = n, completion_tokens = 0, total_tokens = n),
       tool_calls = if (!is.null(tool_name)) list(list(id = "c", name = tool_name, arguments = args)))
}

test_that("stream snapshots keep additive cache fields and cached subsets separate", {
  u <- list(input_tokens = 10, output_tokens = 5, cache_read_input_tokens = 100,
            cache_creation_input_tokens = 20)
  agg <- SSEAggregator$new(function(...) NULL)
  map_anthropic_chunk("message_start", list(message = list(usage = u)), agg)
  for (n in c(3, 5, 5)) map_anthropic_chunk("message_delta", list(usage = list(output_tokens = n)), agg)
  sync <- anthropic_usage_with_cache(u)
  expect_equal(agg$build_result()$usage$total_tokens, 135)
  for (usage in list(sync, agg$build_result()$usage)) {
    model <- MockModel$new(list(list(text = "done", finish_reason = "stop", usage = usage)))
    out <- generate_text(model, "test")
    expect_equal(out$usage$total_tokens, 135)
    expect_equal(out$usage$cache_read_input_tokens, 100)
    expect_equal(out$usage$cache_creation_input_tokens, 20)
  }
  cached <- list(prompt_tokens = 100, completion_tokens = 5, total_tokens = 105,
                 prompt_tokens_details = list(cached_tokens = 90))
  agg <- SSEAggregator$new(function(...) NULL)
  agg$on_usage(cached)
  agg$on_usage(cached)
  model <- MockModel$new(list(list(text = "ok", finish_reason = "stop", usage = agg$build_result()$usage)))
  model$model_id <- "gpt-4o"
  out <- generate_text(model, "test")
  expect_equal(out$usage$cached_tokens, 90)
  expect_equal(out$cost_usd, (10 * 2.5 + 90 * 1.25 + 5 * 10) / 1e6)
})

test_that("policy and finalizer calls contribute tokens without inflating steps", {
  for (stream in c(TRUE, FALSE)) {
    m <- MockModel$new(list(meter_response("", 1, "fetch"), meter_response("", 2),
                            meter_response("answer", 7)))
    f <- if (stream) stream_text else generate_text
    result <- f(m, "task", tools = list(tool("fetch", "get", function() "ok")))
    expect_equal(result$steps, 2)
    expect_equal(result$usage$total_tokens, 10)
    expect_equal(result$task_state$budget$model_calls, 3)
    expect_identical(vapply(result$usage_records, function(x) x$purpose, ""),
                     c("main", "main", "finalizer"))
  }
  withr::local_options(aisdk.agent_runtime.llm_policy = TRUE)
  m <- MockModel$new(list(meter_response("", 1, "fetch"),
                          meter_response('{"decision":"continue"}', 8), meter_response("yes", 2)))
  out <- generate_text(m, "task", tools = list(tool("fetch", "get", function() "ok")))
  expect_equal(out$usage$total_tokens, 11)
  expect_equal(out$usage_records[[2]]$purpose, "policy")
  expect_equal(out$usage_coverage$priced_calls, 0)
  expect_true(is.na(out$cost_usd))
})

test_that("agent delegation validates required task and preserves optional context", {
  for (args in list(list(task = "one"), list(task = "two", context = "extra"))) {
    m <- MockModel$new(list(meter_response("done", 4)))
    t <- create_agent("helper", "answer", model = m)$as_tool()
    expect_identical(unname(unlist(t$parameters$required)), "task")
    expect_equal(t$run(args), "done")
    body <- unlist(m$last_params$messages)
    expect_true(any(grepl(args$task, body)))
    if (!is.null(args$context)) expect_true(any(grepl(args$context, body)))
    expect_error(t$run(list(context = "missing")), "task")
  }
  m <- MockModel$new(list(list(text = "partial", finish_reason = "cancelled")))
  t <- create_agent("helper", "answer", model = m)$as_tool()
  expect_error(t$run(list(task = "test")), "cancelled")
})

test_that("parent totals price delegated models once and retain the child run id", {
  child <- MockModel$new(list(meter_response("done", 20)))
  child$model_id <- "claude-sonnet"
  delegate <- create_agent("helper", "answer", model = child)$as_tool()
  m <- MockModel$new(list(meter_response("", 5, delegate$name, list(task = "ask")),
                          meter_response("done", 10)))
  m$model_id <- "gpt-4o"
  tel <- create_telemetry(emit = FALSE)
  s <- create_chat_session(model = m, tools = list(delegate), hooks = tel$as_hooks())
  x <- s$send("delegate")
  expect_equal(x$usage$total_tokens, 35)
  expect_equal(x$cost_usd, (15 * 2.5 + 20 * 3) / 1e6)
  expect_equal(s$stats()$total_cost_usd, x$cost_usd)
  expect_equal(tail(tel$get_events(), 1)[[1]]$estimated_cost_usd, x$cost_usd)
  expect_length(unique(vapply(x$usage_records, function(rec) rec$call_id, "")), 3)
  expect_identical(x$usage_records[[2]]$parent_run_id, x$task_state$run_id)
  expect_false(identical(x$usage_records[[2]]$run_id, x$task_state$run_id))
})

test_that("cached tools preserve routing, validation and delegation metadata", {
  tag <- list(custom = "retained", validate_arguments = TRUE, delegatable = FALSE)
  t <- tool("task", "test", function() "ok", layer = "computer", meta = tag)
  cached <- cache_tool(t)
  expect_identical(cached$layer, t$layer)
  expect_identical(cached$meta, tag)
  expect_equal(cached$run(list()), "ok")
  expect_equal(cached$run(list()), "ok")
})

test_that("nested sub-sessions and missing prices contribute once to coverage", {
  m <- MockModel$new(list(meter_response("", 5, "sub_session_query", list(task = "child")),
                          meter_response("child result", 17), meter_response("done", 3)))
  s <- create_chat_session(model = m)
  s$set_context_management_mode("adaptive")
  x <- s$send("parent")
  expect_equal(x$usage$total_tokens, 25)
  expect_equal(x$steps, 2)
  expect_equal(x$usage_coverage$model_calls, 3)
  expect_identical(x$usage_records[[2]]$parent_run_id, x$task_state$run_id)
  expect_equal(x$all_tool_results[[1]]$raw_result$usage$total_tokens, 17)
  expect_equal(s$stats()$model_calls, 3L)
  expect_equal(s$stats()$unpriced_calls, 3L)
  expect_false(x$usage_coverage$complete)
  expect_true(is.na(x$cost_usd))
})

test_that("fallback keeps the failed attempt as unknown and prices the successful call", {
  bad <- MockModel$new(list(function(p) stop("Failed to perform HTTP request: timeout")))
  good <- MockModel$new(list(meter_response("yes", 5)))
  good$model_id <- "gpt-4o"
  x <- suppressMessages(generate_text_fallback("go", list(bad, good)))
  expect_equal(x$usage$total_tokens, 5)
  expect_equal(x$cost_usd, 5 * 2.5 / 1e6)
  expect_equal(x$usage_coverage$model_calls, 2L)
  expect_equal(x$usage_coverage$known_calls, 1L)
  expect_equal(x$usage_coverage$priced_calls, 1L)
  expect_false(x$usage_coverage$complete)
  expect_identical(vapply(x$usage_records, function(r) r$attempt, 0L), 1:2)
})

test_that("Responses usage normalizes cached inputs and reasoning equally in both modes", {
  u <- list(input_tokens = 100, output_tokens = 5, total_tokens = 105,
            input_tokens_details = list(cached_tokens = 90),
            output_tokens_details = list(reasoning_tokens = 3))
  reply <- list(status = "completed", usage = u, output = list(list(type = "message",
                  content = list(list(text = "ok")))))
  testthat::local_mocked_bindings(
    post_to_api = function(...) reply,
    stream_responses_api = function(url, headers, body, callback, ...) {
      callback("response.completed", list(response = reply), FALSE)
      callback(NULL, NULL, TRUE)
    }, .package = "aisdk"
  )
  m <- create_openai(api_key = "fake")$responses_model("gpt-4o")
  for (x in list(generate_text(m, "hi"), stream_text(m, "hi", callback = function(...) NULL))) {
    expect_equal(x$usage$cached_tokens, 90)
    expect_equal(x$usage$reasoning_tokens, 3)
    expect_equal(x$usage$total_tokens, 105)
    expect_equal(x$cost_usd, (10 * 2.5 + 90 * 1.25 + 5 * 10) / 1e6)
  }
})

test_that("a child cannot spend more than its model allowance via explicit delegation", {
  delegate_model <- MockModel$new(list(meter_response("unused", 100)))
  delegate <- create_agent("delegate", "answer", model = delegate_model)$as_tool()
  delegate$meta <- list(delegatable = TRUE)
  m <- MockModel$new(list(meter_response("", 5, delegate$name, list(task = "test"))))
  s <- create_chat_session(model = m, tools = list(delegate))
  x <- sub_session_query(s, "bounded", budget = list(max_model_calls = 1L))
  expect_false(x$success)
  expect_equal(x$reason, "max_model_calls")
  expect_length(delegate_model$responses, 1L)
  expect_equal(x$usage$total_tokens, 5)
})

test_that("a missing usage report is explicit in suite coverage and optional strict checks", {
  task <- eval_task("count", "test", check = function(x) TRUE)
  m <- MockModel$new(list(list(text = "ok", finish_reason = "stop")))
  x <- run_eval_suite(list(task), model = m)
  expect_equal(x$usage_coverage$known_calls, 0)
  expect_equal(x$usage_coverage$model_calls, 1)
  expect_false(x$usage_coverage$complete)
  out <- generate_text(MockModel$new(list(list(text = "ok", finish_reason = "stop"))), "task")
  expect_true(is.na(expect_run_within(out, max_tokens = 5L)$total_tokens))
  withr::local_options(aisdk.eval.strict_usage = TRUE)
  expect_error(expect_run_within(out, max_tokens = 5L), "unknown")
})
