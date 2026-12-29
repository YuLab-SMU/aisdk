runtime_reply <- function(reason = "stop", text = "ok") {
  list(text = text, finish_reason = reason)
}

runtime_request <- function(ids = "a") {
  list(text = "", finish_reason = "tool_calls", tool_calls = lapply(ids, function(id) {
    list(id = id, name = "count", arguments = list())
  }))
}

runtime_timeout <- function(params) stop("Failed to perform HTTP request: timeout")

test_that("nonempty partial output, refusal and cancellation cannot report success", {
  for (why in c("length", "max_tokens", "MAX_TOKENS", "incomplete",
                "content_filter", "cancelled", "error")) {
    out <- generate_text(MockModel$new(list(runtime_reply(why))), "hello")
    expect_identical(out$finish_reason, why)
    expect_identical(out$text, "ok")
    expect_false(identical(out$task_state$status, "completed"), info = why)
    expect_false(identical(out$decision$reason, "completed"))
    expect_identical(out$run_state, out$task_state)
  }
  out <- generate_text(MockModel$new(list(runtime_reply())), "hello")
  expect_identical(out$task_state$status, "completed")
  tasks <- list(eval_task("cut", "test", check = function(x) TRUE))
  expect_equal(run_eval_suite(tasks, model = MockModel$new(list(runtime_reply("length"))))$passed, 0L)
})

test_that("timeouts agree across structured stream, child, telemetry and fallback", {
  tel <- create_telemetry(trace_id = "test", emit = FALSE)
  seen <- new.env(parent = emptyenv())
  seen$events <- list()
  fail <- function() MockModel$new(list(runtime_timeout))
  x <- suppressMessages(stream_text(fail(), "test", hooks = tel$as_hooks(),
    on_event = function(e) seen$events <- c(seen$events, list(e))))
  expect_identical(x$task_state$status, "blocked")
  expect_identical(tail(tel$get_events(), 1)[[1]]$status, "blocked")
  expect_length(seen$events, 1L)
  expect_true(seen$events[[1]]$done)
  expect_identical(seen$events[[1]]$status, "blocked")
  expect_identical(seen$events[[1]]$reason, "network_error")
  sub <- suppressMessages(sub_session_query(create_chat_session(model = fail()), "test"))
  expect_false(sub$success)
  expect_identical(sub$reason, "network_error")
  backup <- MockModel$new(list(runtime_reply(text = "recovered")))
  out <- suppressMessages(generate_text_fallback("test", list(fail(), backup),
    on_fallback = function(from, to, e) seen$error <- e))
  expect_s3_class(seen$error, "error")
  expect_equal(out$text, "recovered")
})

test_that("a transport failure after a tool or partial output cannot replay the task", {
  seen <- new.env(parent = emptyenv())
  seen$calls <- 0L
  toolset <- list(tool("count", "counter", function() {
    seen$calls <- seen$calls + 1L
    "written"
  }))
  backup <- MockModel$new(list(runtime_reply()))
  first <- MockModel$new(list(runtime_request(), runtime_timeout))
  x <- suppressMessages(generate_text_fallback("test", list(first, backup), tools = toolset))
  expect_identical(x$task_state$status, "blocked")
  expect_false(x$task_state$details$retryable)
  expect_length(backup$responses, 1L)
  api_error <- function(p) rlang::abort("server error", class = "aisdk_api_error")
  expect_error(generate_text_fallback("test", list(MockModel$new(list(runtime_request(), api_error)),
                                                   backup), tools = toolset), "server error")
  expect_equal(seen$calls, 2L)
  expect_length(backup$responses, 1L)
  partial <- function(p) rlang::abort("partial", class = "aisdk_stream_partial_error")
  expect_error(generate_text_fallback("test", list(MockModel$new(list(partial)), backup)), "partial")
  expect_length(backup$responses, 1L)
})

test_that("end hook errors do not reclassify successful tools or skip another call", {
  seen <- new.env(parent = emptyenv())
  seen$runs <- seen$ends <- 0L
  seen$events <- list()
  count <- tool("count", "counter", function() {
    seen$runs <- seen$runs + 1L
    "saved"
  })
  hooks <- create_hooks(on_tool_end = function(...) {
    seen$ends <- seen$ends + 1L
    stop("observer failed")
  })
  m <- MockModel$new(list(runtime_request(c("a", "b")), runtime_reply()))
  x <- stream_text(m, "test", tools = list(count), hooks = hooks,
                   on_event = function(e) seen$events <- c(seen$events, list(e)))
  expect_equal(seen$runs, 2L)
  expect_equal(seen$ends, 2L)
  expect_identical(vapply(x$all_tool_results, function(r) r$status, ""),
                   c("succeeded", "succeeded"))
  expect_true(all(vapply(x$all_tool_results, function(r) !r$is_error, logical(1))))
  expect_match(x$all_tool_results[[1]]$observer_error, "observer failed")
  expect_identical(seen$events, x$stream_events)
  types <- vapply(seen$events, function(e) e$type, "")
  expect_identical(types, c("tool_start", "tool_result", "tool_start", "tool_result",
                            "text_delta", "final_text", "done"))
  expect_identical(vapply(seen$events, function(e) e$sequence, 0L), seq_along(types))
  expect_true(all(vapply(seen$events, function(e) identical(e$run_id, x$task_state$run_id), TRUE)))
  expect_identical(seen$events[[2]]$tool_call_id, "a")
  expect_identical(tail(seen$events, 1L)[[1]]$status, "completed")
})

test_that("repeated requests and denials are distinguishable from execution", {
  counter <- tool("count", "counter", function() "ok")
  model <- MockModel$new(c(lapply(letters[1:4], runtime_request), list(runtime_reply())))
  s <- create_chat_session(model = model, tools = list(counter))
  out <- s$send("repeat")
  expect_identical(out$task_state$status, "blocked")
  expect_length(out$all_tool_calls, 4L)
  expect_length(out$all_tool_results, 4L)
  expect_identical(out$all_tool_results[[4]]$status, "not_started")
  expect_equal(out$task_state$budget$tool_calls_started, 3L)
  expect_equal(s$stats()$tool_calls_started, 3L)
  expect_equal(expect_run_within(out, max_tool_calls = 3L)$tool_calls, 3L)
  refused <- execute_tool_calls(runtime_request()$tool_calls, list(counter),
                                hooks = create_hooks(on_tool_approval = function(...) FALSE))
  expect_identical(refused[[1]]$status, "denied")
  expect_false(refused[[1]]$started)
})

test_that("nested sandbox calls receive their own approval and cannot run on denial", {
  seen <- new.env(parent = emptyenv())
  seen$runs <- 0L
  seen$names <- character()
  hooks <- create_hooks(on_tool_approval = function(t, args) {
    seen$names <- c(seen$names, t$name)
    t$name != "count"
  })
  counter <- tool("count", "counter", function() {
    seen$runs <- seen$runs + 1L
    "ok"
  })
  req <- runtime_request()
  req$tool_calls[[1]]$name <- "execute_r_code"
  req$tool_calls[[1]]$arguments <- list(code = "print(count())")
  x <- generate_text(MockModel$new(list(req, runtime_reply())), "test",
                     hooks = hooks, tools = list(counter), sandbox = TRUE)
  expect_identical(seen$names, c("execute_r_code", "count"))
  expect_equal(seen$runs, 0L)
  expect_identical(x$task_state$status, "blocked")
  expect_equal(x$task_state$budget$tool_calls_denied, 1L)
})

test_that("a failed batch retains individual results, including tools never started", {
  tools <- list(tool("count", "counter", function() "ok"))
  seen <- new.env(parent = emptyenv())
  seen$n <- 0L
  hooks <- create_hooks(on_tool_approval = function(...) {
    seen$n <- seen$n + 1L
    seen$n == 1L
  })
  out <- generate_text(MockModel$new(list(runtime_request(letters[1:3]))), "test",
                       tools = tools, hooks = hooks)
  expect_identical(vapply(out$all_tool_results, function(r) r$status, ""),
                   c("succeeded", "denied", "not_started"))
  expect_equal(out$task_state$budget$tool_calls_started, 1L)
  expect_equal(out$task_state$budget$tool_calls_succeeded, 1L)
  expect_equal(seen$n, 2L)
})

test_that("a tool error survives a second error in its observer", {
  hooks <- create_hooks(on_tool_end = function(...) stop("observer"))
  tools <- list(tool("count", "counter", function() stop("original")))
  out <- execute_tool_calls(runtime_request()$tool_calls, tools, hooks)[[1]]
  expect_match(out$result, "original")
  expect_identical(out$observer_error, "observer")
  expect_identical(out$status, "failed")
  expect_true(out$started)
})

test_that("failed serialization does not imply the tool never ran", {
  x <- tool("count", "counter", function() new.env(parent = emptyenv()))
  out <- execute_tool_calls(runtime_request(letters[1:2])$tool_calls, list(x))
  expect_true(out[[1]]$started)
  expect_identical(out[[1]]$status, "serialization_error")
  expect_identical(out[[2]]$status, "not_started")
})

test_that("typed stream errors are terminal exactly once even after visible output", {
  seen <- new.env(parent = emptyenv())
  seen$events <- list()
  collect <- function(e) seen$events <- c(seen$events, list(e))
  stream <- R6::R6Class("PartialStream", inherit = MockModel, public = list(
    do_stream = function(params, callback) {
      callback("partial", FALSE)
      runtime_timeout(params)
    }
  ))
  out <- suppressMessages(stream_text(stream$new(), "hello", on_event = collect))
  expect_true(out$task_state$details$partial_output)
  expect_false(out$task_state$details$retryable)
  expect_identical(out$text, "partial")
  expect_equal(sum(vapply(seen$events, function(e) e$done, TRUE)), 1)
  expect_identical(tail(seen$events, 1)[[1]]$status, "blocked")
  for (where in c("provider", "hook")) {
    seen$events <- list()
    fail <- function(...) stop("test failure")
    model <- if (where == "provider") MockModel$new(list(fail)) else MockModel$new()
    hooks <- if (where == "hook") create_hooks(on_generation_end = fail)
    expect_error(stream_text(model, "test", on_event = collect, hooks = hooks), "test failure")
    expect_equal(sum(vapply(seen$events, function(e) e$done, TRUE)), 1)
    expect_identical(tail(seen$events, 1)[[1]]$status, "error")
  }
})

test_that("a truncated finalizer cannot make an incomplete task successful", {
  m <- MockModel$new(list(runtime_request(), runtime_reply(text = ""), runtime_reply("length")))
  out <- generate_text(m, "test", tools = list(tool("count", "counter", function() "ok")))
  expect_identical(out$finish_reason, "length")
  expect_identical(out$decision$reason, "length")
  expect_identical(out$task_state$status, "blocked")
})

test_that("legacy callbacks are per step and typed cancellation is per run", {
  seen <- new.env(parent = emptyenv())
  seen$n <- 0L
  tools <- list(tool("count", "counter", function() "ok"))
  x <- stream_text(MockModel$new(list(runtime_request(), runtime_reply())), "test",
                   tools = tools, callback = function(text, done) {
                     if (done) seen$n <- seen$n + 1L
                   })
  expect_equal(seen$n, 2)
  events <- new.env(parent = emptyenv())
  x <- stream_text(MockModel$new(list(runtime_reply("cancelled", ""))), "test",
                   on_event = function(e) events$last <- e)
  expect_identical(events$last$status, "cancelled")
  expect_true(events$last$done)
  expect_identical(x$task_state$status, "cancelled")
})

test_that("a policy decision has the same terminal status at every boundary", {
  withr::local_options(aisdk.agent_runtime.llm_policy = TRUE)
  expected <- c(continue = "completed", finalize = "completed", ask_user = "waiting_user",
                blocked = "blocked", abort_for_safety = "aborted_safety")
  for (boundary in c("window", "tool_error", "total")) {
    for (choice in names(expected)) {
      policy <- runtime_reply(text = sprintf('{"decision":"%s","reason":"policy"}', choice))
      model <- MockModel$new(list(runtime_request(), policy, runtime_reply()))
      tools <- list(tool("count", "counter", function() {
        if (boundary == "tool_error") stop("tool failed")
        "ok"
      }))
      x <- run_agent_runtime(model, messages = list(list(role = "user", content = "test")),
                             tools = tools, max_steps = if (boundary == "window") 1L else 3L,
                             policy_config = list(max_total_steps = if (boundary == "total") 1L else 5L))
      target <- if (boundary == "total" && choice == "continue") "blocked" else expected[[choice]]
      expect_identical(x$task_state$status, target, info = paste(boundary, choice))
      expect_identical(x$task_state$can_finalize, target == "completed")
    }
  }
})

test_that("script repair requires explicit idempotence and rechecks changed arguments", {
  log <- new.env(parent = emptyenv())
  log$n <- 0L
  log$checks <- 0L
  make_script <- function(idempotent) {
    tool("execute_skill_script", "script", z_empty_object(), function(args) {
      log$n <- log$n + 1L
      "Script execution error: failed"
    }, meta = list(idempotent = idempotent))
  }
  calls <- list(list(id = "script", name = "execute_skill_script",
                     arguments = list(script_name = "summary.R", args = list(dataset = "d"))))
  hooks <- create_hooks(on_tool_approval = function(tool, args) {
    log$checks <- log$checks + 1L
    is.null(args$args[["data"]])
  })
  x <- execute_tool_calls(calls, list(make_script(FALSE)), hooks)
  expect_equal(log$n, 1L)
  expect_equal(log$checks, 1L)
  expect_identical(x[[1]]$status, "failed")
  y <- execute_tool_calls(calls, list(make_script(TRUE)), hooks)
  expect_identical(y[[1]]$status, "denied")
  expect_equal(y[[1]]$attempt, 2L)
  expect_equal(log$n, 2L)
  expect_equal(log$checks, 3L)
})

test_that("interrupts preserve earlier attempts and stop the batch", {
  log <- new.env(parent = emptyenv())
  log$n <- 0L
  log$events <- list()
  count <- tool("count", "counter", function() {
    log$n <- log$n + 1L
    if (log$n == 2L) signalCondition(structure(list(), class = c("interrupt", "condition")))
    "saved"
  })
  err <- tryCatch(stream_text(MockModel$new(list(runtime_request(letters[1:3]))), "test",
    tools = list(count), on_event = function(e) log$events <- c(log$events, list(e))),
    interrupt = function(e) e)
  expect_s3_class(err, "interrupt")
  expect_equal(log$n, 2L)
  expect_identical(vapply(attr(err, "tool_attempts"), function(x) x$status, ""),
                   c("succeeded", "unknown", "not_started"))
  expect_identical(tail(log$events, 1)[[1]]$status, "cancelled")
  expect_equal(sum(vapply(log$events, function(e) e$done, TRUE)), 1L)
})

test_that("a permanent HTTP error or a guardrail cannot trigger fallback", {
  backup <- MockModel$new(list(runtime_reply()))
  reject <- function(p) rlang::abort("invalid timeout parameter", class = "aisdk_api_error",
                                     status = 400L)
  expect_error(generate_text_fallback("test", list(MockModel$new(list(reject)), backup)),
               "invalid timeout parameter")
  expect_length(backup$responses, 1L)
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  hooks <- create_hooks(on_generation_start = function(...) {
    calls$n <- calls$n + 1L
    stop("approval timeout")
  })
  expect_error(generate_text_fallback("test", list(MockModel$new(), backup), hooks = hooks),
               "approval timeout")
  expect_equal(calls$n, 1L)
  fail <- function(p) rlang::abort("busy", class = "aisdk_api_error", status = 429L)
  out <- generate_text_fallback("test", list(MockModel$new(list(fail)), backup))
  expect_equal(out$text, "ok")
  expect_length(backup$responses, 0L)
})

test_that("unavailable tools and invalid inputs do not count as executions", {
  x <- tool("count", "counter", z_object(key = z_string()), function(args) "ok",
            meta = list(validate_arguments = TRUE))
  request <- runtime_request(letters[1:2])
  request$tool_calls[[1]]$name <- "unavailable_tool"
  out <- generate_text(MockModel$new(list(request, runtime_reply())), "test", tools = list(x))
  expect_equal(out$task_state$budget$tool_calls_started, 0L)
  expect_identical(vapply(out$tool_attempts, function(a) a$status, ""),
                   c("not_started", "invalid_arguments"))
  expect_false(out$all_tool_results[[1]]$is_error)
  expect_match(out$all_tool_results[[1]]$result, "not available")
})

test_that("a network failure while summarizing completed work cannot replay tools", {
  m <- MockModel$new(list(runtime_request(), runtime_reply(text = ""), runtime_timeout))
  backup <- MockModel$new(list(runtime_reply()))
  out <- generate_text_fallback("test", list(m, backup),
                                tools = list(tool("count", "counter", function() "ok")))
  expect_identical(out$task_state$status, "blocked")
  expect_identical(out$decision$reason, "network_error")
  expect_equal(out$task_state$budget$tool_calls_started, 1L)
  expect_length(backup$responses, 1L)
})

test_that("legacy stream_text callback retains partial text on mid-stream network error", {
  seen <- new.env(parent = emptyenv())
  seen$chunks <- character()
  stream <- R6::R6Class("LegacyPartialStream", inherit = MockModel, public = list(
    do_stream = function(params, callback) {
      callback("hello ", FALSE)
      callback("world", FALSE)
      runtime_timeout(params)
    }
  ))
  out <- suppressMessages(stream_text(stream$new(), "hi", callback = function(chunk, done) {
    if (!is.null(chunk)) seen$chunks <- c(seen$chunks, chunk)
  }))
  expect_identical(seen$chunks, c("hello ", "world"))
  expect_identical(out$task_state$status, "blocked")
  expect_true(out$task_state$details$partial_output)
  expect_identical(out$text, "hello world")
})

test_that("sandbox tools can return native R objects without failing JSON serialization", {
  fit_tool <- tool("fit_lm", "Fit model", function() stats::lm(mpg ~ wt, data = mtcars))
  req <- runtime_request()
  req$tool_calls[[1]]$name <- "execute_r_code"
  req$tool_calls[[1]]$arguments <- list(code = "m <- fit_lm(); print(length(stats::coef(m)))")
  out <- generate_text(MockModel$new(list(req, runtime_reply(text = "ok"))), "fit",
                       tools = list(fit_tool), sandbox = TRUE)
  expect_identical(out$task_state$status, "completed")
  expect_false(out$all_tool_results[[1]]$is_error)
  expect_match(out$all_tool_results[[1]]$result, "2")
})

test_that("reasoning exhaustion on small max_tokens records diagnostic truncation_cause and readable blocker", {
  m <- MockModel$new(list(list(
    text = "",
    reasoning = "Thinking step by step about the problem...",
    finish_reason = "length",
    usage = list(prompt_tokens = 20, completion_tokens = 64, reasoning_tokens = 64, total_tokens = 84)
  )))
  out <- generate_text(m, "solve this", max_tokens = 64)
  expect_identical(out$finish_reason, "length")
  expect_identical(out$decision$reason, "length")
  expect_identical(out$task_state$status, "blocked")
  expect_identical(out$task_state$details$truncation_cause, "reasoning_exhausted_max_tokens")
  expect_match(out$task_state$blocker, "reasoning", ignore.case = TRUE)
  expect_match(out$task_state$blocker, "max_tokens", fixed = TRUE)

  # Normal non-empty length truncation must not be mislabeled as reasoning exhaustion.
  m_partial <- MockModel$new(list(list(
    text = "Partial visible answer...",
    reasoning = "short thought",
    finish_reason = "length",
    usage = list(prompt_tokens = 20, completion_tokens = 64, reasoning_tokens = 10, total_tokens = 84)
  )))
  out_partial <- generate_text(m_partial, "write an essay", max_tokens = 64)
  expect_identical(out_partial$task_state$status, "blocked")
  expect_null(out_partial$task_state$details$truncation_cause)
  expect_identical(out_partial$task_state$blocker, "length")
})

test_that("custom provider preserves catalog reasoning capability without altering max_tokens wire format", {
  p <- create_custom_provider(
    "magpie_test",
    "http://127.0.0.1:3425/v1",
    api_format = "chat_completions",
    supports_native_tools = TRUE
  )
  m <- aisdk:::enrich_language_model_capabilities(p$language_model("westlakehpc/glm-5.3-flash"))
  expect_true(m$has_capability("reasoning"))
  expect_false(m$has_capability("is_reasoning_model"))
  payload <- m$build_payload(list(
    messages = list(list(role = "user", content = "hi")),
    max_tokens = 128
  ))
  expect_equal(payload$body$max_tokens, 128)
  expect_null(payload$body$max_completion_tokens)
})
