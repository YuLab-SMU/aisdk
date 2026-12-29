budget_call <- function(ids = "one") {
  list(text = "", finish_reason = "tool_calls", tool_calls = lapply(ids, function(id) {
    list(id = id, name = "fetch", arguments = list())
  }))
}

test_that("final request estimates include structured arguments, language and schema", {
  thin <- list(list(role = "assistant", content = ""))
  fat <- thin
  fat[[1]]$tool_calls <- list(list(id = "c", name = "fetch", arguments = strrep("x", 40000)))
  expect_gte(estimate_prompt_tokens(fat) - estimate_prompt_tokens(thin), 10000)
  msg <- list(list(role = "user", content = strrep("\u6570", 1000)))
  expect_gte(estimate_prompt_tokens(msg), 1000)
  huge <- tool("fetch", strrep("schema", 4000), function() "ok")
  m <- MockModel$new()
  s <- create_chat_session(model = m, tools = list(huge))
  s$set_model_options(context_window = 1024L, max_output_tokens = 256L)
  out <- s$send("test")
  expect_identical(out$decision$reason, "context_limit")
  expect_identical(out$task_state$status, "blocked")
  expect_null(m$last_params)
  expect_equal(out$steps, 0L)
})

test_that("large tool results stay local and bounded lookups expire on clear", {
  for (stream in c(FALSE, TRUE)) {
    payload <- paste0("prefix", strrep("X", 80000L), "suffix")
    m <- MockModel$new(list(budget_call(c("one", "two")), list(text = "done", finish_reason = "stop")))
    s <- create_chat_session(model = m, tools = list(tool("fetch", "log", function() payload)))
    s$set_model_options(context_window = 4096L)
    s$set_context_management_mode("adaptive")
    out <- if (stream) s$send_stream("read", function(...) NULL) else s$send("read")
    expect_identical(out$task_state$status, "completed")
    budget <- out$task_state$budget$requests
    expect_length(budget, 2L)
    last <- budget[[2]]
    expect_lte(last$estimated_tokens, last$input_limit)
    expect_lt(last$input_limit, 4096)
    expect_gt(last$before_tokens, last$estimated_tokens)
    expect_identical(out$all_tool_results[[1]]$raw_result, payload)
    messages <- m$last_params$messages
    expect_identical(vapply(tail(messages, 2), function(x) x$tool_call_id, ""), c("one", "two"))
    expect_lt(estimate_prompt_tokens(messages), last$input_limit)
    id <- out$all_tool_results[[1]]$handle_id
    expect_match(tail(messages, 2)[[1]]$content, id, fixed = TRUE)
    expect_match(context_get(s, id, "full")$content, "prefix")
    getter <- find_tool(m$last_params$tools, "context_get")
    expect_identical(getter$run(list(handle_id = id, detail = "full", offset = 80006L, limit = 6L))$content,
                     "suffix")
    s$clear_history()
    expect_error(context_get(s, id, "full"), "expired|not found")
  }
})

test_that("old history can be pruned without losing the current request or a tool pair", {
  m <- MockModel$new(list(budget_call(), list(text = "ok", finish_reason = "stop")))
  s <- create_chat_session(model = m, system_prompt = "fixed",
                           tools = list(tool("fetch", "read", function() "value")))
  s$set_model_options(context_window = 1024L, max_output_tokens = 128L)
  s$append_message("user", strrep("A", 6000L))
  s$append_message("assistant", "old")
  out <- s$send("current")
  expect_identical(out$text, "ok")
  messages <- m$last_params$messages
  expect_identical(messages[[1]]$content, "fixed")
  expect_identical(tail(messages, 3)[[1]]$content, "current")
  expect_identical(tail(messages, 2)[[1]]$tool_calls[[1]]$id, "one")
  expect_identical(tail(messages, 1)[[1]]$tool_call_id, "one")
  expect_equal(nchar(s$get_history()[[1]]$content), 6000L)
})

test_that("a run without a session can page large tables by row and column", {
  df <- data.frame(a = seq_len(5000), b = rep("large value", 5000))
  seen <- new.env(parent = emptyenv())
  inspect <- function(p) {
    msg <- tail(p$messages, 1)[[1]]$content
    id <- regmatches(msg, regexpr("result:[a-zA-Z0-9_-]+", msg))
    getter <- find_tool(p$tools, "context_get")
    seen$page <- getter$run(list(handle_id = id, detail = "full", offset = 7, limit = 2, columns = "a"))
    list(text = "ok", finish_reason = "stop")
  }
  m <- MockModel$new(list(budget_call(), inspect))
  out <- generate_text(m, "data", tools = list(tool("fetch", "table", function() df)),
                       context_window = 4096L)
  expect_identical(out$text, "ok")
  expect_equal(seen$page$content$a, c(8, 9))
  expect_identical(names(seen$page$content), "a")
  expect_null(m$last_params$context_window)
  expect_identical(out$all_tool_results[[1]]$raw_result, df)
})

test_that("a scoped result cannot be read in a sibling branch, after expiry, or after restore", {
  m <- MockModel$new(list(budget_call(), list(text = "done", finish_reason = "stop")))
  s <- create_chat_session(model = m, tools = list(tool("fetch", "log", function() strrep("x", 10000))))
  out <- s$send("read")
  id <- out$all_tool_results[[1]]$handle_id
  expect_equal(context_get(s, id)$chars, 10000)
  session_fork_branch(s, "sibling")
  expect_error(context_get(s, id), "expired")
  session_checkout_branch(s, "main")
  store <- result_store(s)
  store$entries[[id]]$handle$expires_at <- 0
  expect_error(context_get(s, id), "expired")
  store$entries[[id]]$handle$expires_at <- Inf
  s$restore_from_list(s$as_list())
  expect_error(context_get(s, id), "expired")
})

test_that("oversized follow-up arguments and auxiliary requests are stopped before dispatch", {
  req <- budget_call()
  req$tool_calls[[1]]$arguments <- list(x = strrep("z", 20000))
  m <- MockModel$new(list(req, list(text = "must remain", finish_reason = "stop")))
  log <- new.env(parent = emptyenv())
  x <- stream_text(m, "task", context_window = 1024,
                   tools = list(tool("fetch", "test", function(x) "ok")),
                   on_event = function(e) log$last <- e)
  expect_identical(x$decision$reason, "context_limit")
  expect_length(m$responses, 1)
  expect_equal(x$steps, 1L)
  expect_equal(x$task_state$budget$tool_calls_started, 1L)
  expect_identical(log$last$reason, "context_limit")
  expect_false(tail(x$task_state$budget$requests, 1)[[1]]$sent)
  # A small main call fits, the hidden policy prompt does not.
  withr::local_options(aisdk.agent_runtime.llm_policy = TRUE)
  m <- MockModel$new(list(budget_call(), list(text = "normal", finish_reason = "stop")))
  x <- generate_text(m, "task", context_window = 340,
                     tools = list(tool("fetch", "test", function() "ok")))
  checks <- x$task_state$budget$requests
  expect_identical(checks[[2]]$purpose, "policy")
  expect_false(checks[[2]]$sent)
  expect_equal(x$steps, 2L)
  expect_identical(x$text, "normal")
})

test_that("server history counts toward the input limit even when only a delta is sent", {
  seen <- new.env(parent = emptyenv())
  seen$ids <- character()
  testthat::local_mocked_bindings(post_to_api = function(url, headers, body, ...) {
    seen$ids <- c(seen$ids, body$previous_response_id %||% "-")
    list(id = "one", status = "completed", usage = list(input_tokens = 3900, output_tokens = 100),
         output = list(list(type = "message", content = list(list(text = "ok")))))
  }, .package = "aisdk")
  m <- create_openai(api_key = "fake", responses_state_mode = "auto")$responses_model("gpt-5")
  s <- create_chat_session(model = m)
  s$set_model_options(context_window = 4096)
  s$send("first")
  x <- s$send("second")
  expect_identical(seen$ids, c("-", "-"))
  expect_true(x$task_state$budget$requests[[1L]]$cursor_reset)
})

test_that("selected result handles are discoverable but cannot cross a shared R environment", {
  env <- new.env(parent = baseenv())
  m <- MockModel$new(list(budget_call(), list(text = "done", finish_reason = "stop")))
  s <- ChatSession$new(model = m, envir = env, tools = list(tool("fetch", "log", function() {
    strrep("x", 10000)
  })))
  out <- s$send("read")
  id <- out$all_tool_results[[1]]$handle_id
  other <- ChatSession$new(model = m, envir = env, metadata = list(console_session_id = session_store_id(s)))
  expect_error(context_get(other, id), "expired")
  expect_identical(context_search(s, "", kinds = "tool_result")[[1]]$id, id)
  session_fork_branch(s)
  s$clear_history()
  session_checkout_branch(s, "main")
  expect_equal(context_get(s, id)$chars, 10000)
  m$responses <- list(function(p) {
    get <- find_tool(p$tools, "context_get")
    page <- get$run(list(handle_id = id, detail = "full", limit = 3L))
    list(text = page$content, finish_reason = "stop")
  })
  expect_identical(sub_session_query(s, "take three", context_handles = id)$summary, "xxx")
})

test_that("even a short media URL and the requested answer require input space", {
  img <- list(list(role = "user", content = list(list(type = "image_url", image_url = list(url = "local")))))
  expect_gte(estimate_prompt_tokens(img), 1024)
  m <- MockModel$new()
  x <- generate_text(m, "hello", context_window = 512, max_tokens = 510)
  expect_null(m$last_params)
  expect_identical(x$decision$reason, "context_limit")
  expect_equal(x$task_state$budget$requests[[1]]$output_reserve, 510)
})

test_that("trimming a generated summary keeps system and tool protocol instructions", {
  for (stream in c(FALSE, TRUE)) {
    m <- MockModel$new()
    s <- create_chat_session(model = m)
    s$set_context_management_mode("adaptive")
    state <- s$get_context_state()
    state$compacted_message_count <- 1L
    s$set_context_state(state)
    header <- "fixed\n\n[COMPACTED CONVERSATION CONTEXT]"
    args <- list(model = m, session = s, prompt = "current", context_window = 2048L,
                 tools = list(tool("read", "read", function() "ok")),
                 system_cache_prefix = "fixed", require_post_tool_protocol = TRUE,
                 system = paste0(header, "\n", strrep("summary", 3000L)))
    if (stream) args$callback <- function(...) NULL
    do.call(if (stream) stream_text else generate_text, args)
    expect_identical(m$last_params$messages[[1]]$content,
                     paste(header, post_tool_protocol_system_prompt(FALSE), sep = "\n\n"))
  }
})

test_that("a stream connection retry resends the bounded request without replaying a tool", {
  seen <- new.env(parent = emptyenv())
  seen$attempts <- seen$executions <- 0L
  prepare <- prepare_json_post_request
  testthat::local_mocked_bindings(
    should_skip_internet_check = function() TRUE,
    apply_backoff_jitter = function(...) 0,
    prepare_json_post_request = function(req, body) {
      seen$messages <- body$messages
      prepare(req, body)
    },
    stream_perform_connection = function(req) {
      seen$attempts <- seen$attempts + 1L
      if (seen$attempts == 2L) {
        seen$retry <- req
        stop("Failed to perform HTTP request. Caused by error in open.connection(): cannot open the connection")
      }
      if (seen$attempts == 3L) seen$same <- identical(seen$retry, req)
      delta <- if (seen$attempts == 1L) {
        list(tool_calls = list(list(index = 0, id = "one", type = "function",
                                    `function` = list(name = "fetch", arguments = "{}"))))
      } else list(content = "ok")
      reason <- if (seen$attempts == 1L) "tool_calls" else "stop"
      chunk <- list(choices = list(list(delta = delta, finish_reason = reason)),
                    usage = list(prompt_tokens = 5, completion_tokens = 2))
      resp <- new.env(parent = emptyenv())
      resp$events <- list(list(data = safe_to_json(chunk, auto_unbox = TRUE)), list(data = "[DONE]"))
      resp
    },
    stream_response_status = function(resp) 200L,
    stream_response_is_complete = function(resp) FALSE,
    stream_response_sse = function(resp) {
      event <- resp$events[[1L]]
      resp$events <- resp$events[-1L]
      event
    }, .package = "aisdk"
  )
  m <- create_openai(api_key = "fake", base_url = "https://example.test", api_format = "chat")$model("gpt-4o")
  fetch <- tool("fetch", "log", function() {
    seen$executions <- seen$executions + 1L
    strrep("x", 80000)
  })
  x <- suppressMessages(stream_text(m, "task", tools = list(fetch), max_steps = 3L,
                                    context_window = 4096L, callback = function(...) NULL))
  expect_identical(x$text, "ok")
  expect_equal(seen$attempts, 3L)
  expect_true(seen$same)
  expect_equal(seen$executions, 1L)
  expect_lt(estimate_prompt_tokens(seen$messages), 4096L)
  expect_match(tail(seen$messages, 1L)[[1]]$content, "result:", fixed = TRUE)
  expect_equal(x$usage$total_tokens, 14)
})

test_that("lm tool results serialize safely including long formulas and trim_context_preview tolerates NA", {
  df <- data.frame(
    response_variable_long_name = seq_len(20),
    predictor_alpha_long_name = seq_len(20) * 2,
    predictor_beta_long_name = seq_len(20)^2,
    predictor_gamma_long_name = sin(seq_len(20)),
    predictor_delta_long_name = cos(seq_len(20))
  )
  fit <- stats::lm(
    response_variable_long_name ~ predictor_alpha_long_name + predictor_beta_long_name +
      predictor_gamma_long_name + predictor_delta_long_name,
    data = df
  )
  expect_gt(length(deparse(stats::formula(fit))), 1L)
  t <- tool("fit_model", "Fit linear model", function() fit, meta = list(max_result_chars = 128L))
  m <- MockModel$new(list(
    list(text = "", finish_reason = "tool_calls",
         tool_calls = list(list(id = "f1", name = "fit_model", arguments = list()))),
    list(text = "fitted", finish_reason = "stop")
  ))
  out <- generate_text(m, "fit", tools = list(t))
  expect_identical(out$task_state$status, "completed")
  expect_identical(out$all_tool_results[[1]]$status, "succeeded")
  expect_s3_class(out$all_tool_results[[1]]$raw_result, "lm")
  expect_match(out$all_tool_results[[1]]$result, "^lm ")
  expect_identical(trim_context_preview(NA_character_), "")
  expect_identical(trim_context_preview(c("line1", NA, "line2")), "line1 line2")
})

test_that("text-fallback context_get injection updates transport system prompt without polluting history", {
  payload <- strrep("Z", 10000L)
  m <- MockModel$new()
  m$capabilities <- list(native_tool_calling = FALSE)
  m$responses <- list(
    function(params) {
      list(text = '<tool_call>{"name":"fetch","arguments":{}}</tool_call>', finish_reason = "stop")
    },
    function(params) {
      expect_match(params$messages[[1L]]$content, "context_get", fixed = TRUE)
      list(text = "<final_answer>done</final_answer>", finish_reason = "stop")
    }
  )
  s <- create_chat_session(model = m, system_prompt = "base",
                           tools = list(tool("fetch", "log", function() payload)))
  s$set_model_options(context_window = 4096L)
  out <- s$send("read")
  expect_identical(out$text, "done")
  user_msgs <- Filter(function(msg) identical(msg$role, "user"), out$messages_added)
  expect_false(any(vapply(user_msgs, function(msg) {
    grepl("Native API tool calling is unavailable", msg$content %||% "", fixed = TRUE)
  }, logical(1))))
})

test_that("standalone generate_text propagates aisdk.yaml context_window and max_output_tokens without leaking to payload", {
  old_wd <- getwd()
  tmp <- tempfile("aisdk-budget-cfg-")
  dir.create(tmp)
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive = TRUE)
  }, add = TRUE)
  setwd(tmp)

  writeLines(c(
    "models:",
    "  mock:budget-model:",
    "    context_window: 2048",
    "    max_output_tokens: 512"
  ), "aisdk.yaml")

  m <- MockModel$new(list(list(text = "ok", finish_reason = "stop")))
  m$provider <- "mock"
  m$model_id <- "budget-model"

  out <- generate_text(m, "hello")
  req_meta <- out$task_state$budget$requests[[1L]]
  expect_equal(req_meta$context_window, 2048)
  expect_equal(req_meta$output_reserve, 512)
  # Neither budget-only option should leak into provider request params.
  expect_null(m$last_params$context_window)
  expect_null(m$last_params$max_output_tokens)
})

test_that("gateway model slugs resolve catalog context windows and family heuristics across custom providers", {
  # Catalog exact match after stripping vendor/ prefix and optional :tag
  info <- aisdk:::resolve_known_model_info("magpie", "westlakehpc/glm-5.3-flash")
  expect_false(is.null(info))
  expect_equal(info$context$context_window, 1048576L)

  info_tag <- aisdk:::resolve_known_model_info("magpie", "westlakehpc/glm-5.3-flash:fast")
  expect_false(is.null(info_tag))
  expect_equal(info_tag$context$context_window, 1048576L)

  m_gateway <- MockModel$new(list(list(text = "ok", finish_reason = "stop")))
  m_gateway$provider <- "magpie"
  m_gateway$model_id <- "westlakehpc/glm-5.3-flash"
  out <- generate_text(m_gateway, "hello")
  expect_equal(out$task_state$budget$requests[[1L]]$context_window, 1048576)

  # Provider-agnostic family heuristic fallback for unlisted variants
  expect_equal(aisdk:::infer_session_context_window("custom_gw", "vendor/qwen3-next-preview:fast"), 128000L)
  expect_equal(aisdk:::infer_session_context_window("custom_gw", "vendor/glm-5.9-unlisted"), 128000L)
  expect_equal(aisdk:::infer_session_context_window("custom_gw", "openai/o3-pro-unlisted"), 200000L)
  expect_true(is.na(aisdk:::infer_session_context_window("custom_gw", "totally-unknown-model")))
})
