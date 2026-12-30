isolated_batch <- function(reason = "tool_calls", key = "ok") {
  list(text = "", finish_reason = reason, usage = list(total_tokens = 11L),
       tool_calls = list(list(id = "r1", name = "read", arguments = list(key = key))))
}

isolated_reader <- function(responses, output = "done", meta = list()) {
  m <- MockModel$new(responses)
  log <- new.env(parent = emptyenv())
  log$keys <- character()
  t <- tool("read", "Read by key", z_object(key = z_string()), function(key) {
    log$keys <- c(log$keys, key)
    output
  }, meta = c(list(delegatable = TRUE), meta))
  a <- create_agent("review", "Review", model = m, tools = list(t))
  list(worker = a, model = m, log = log)
}

isolated_done <- function(text = "done") list(text = text, finish_reason = "stop")

test_that("workers without a result reader keep bounded, usable evidence", {
  run <- function(value, cap = NULL) {
    x <- isolated_reader(list(isolated_batch(), isolated_done()), value,
                         list(max_result_chars = cap))
    res <- x$worker$run_isolated("read", "read")
    expect_identical(res$task_state$status, "completed")
    expect_identical(res$all_tool_results[[1]]$raw_result, value)
    expect_null(res$all_tool_results[[1]]$handle_id)
    expect_length(x$model$last_params$tools, 1)
    tail(x$model$last_params$messages, 1L)[[1]]$content
  }
  value <- paste0("top", strrep("\u754c", 8186L), "end")
  expect_identical(run(value), value)
  for (cap in c(128L, 129L, 8192L)) {
    shown <- run(paste0(value, "!"), cap)
    expect_equal(nchar(shown), cap)
    expect_match(shown, "^top")
    expect_match(shown, "Middle omitted")
    expect_match(shown, "end!$")
    expect_false(grepl("context_get", shown))
  }
  expect_equal(nchar(run(paste0(value, "!"))), 8192L)
})

test_that("an incomplete tool batch never runs, even when the prefix is valid", {
  bad <- isolated_batch("length", "prefix")
  bad$text <- "partial candidate"
  bad$tool_calls[[2]] <- list(id = "r2", name = "read", arguments = list())
  x <- isolated_reader(list(bad, function(params) {
    wire <- as.character(jsonlite::toJSON(params$messages, auto_unbox = TRUE))
    expect_false(grepl("prefix|partial candidate|r2", wire))
    expect_match(wire, "Nothing in that batch ran")
    isolated_batch()
  }, isolated_done()))
  res <- x$worker$run_isolated("read", "read", max_tool_calls = 1L)
  expect_identical(x$log$keys, "ok")
  expect_identical(res$task_state$status, "completed")
  expect_length(res$usage_records, 3L)
  expect_equal(res$usage$total_tokens, 22L)
  expect_identical(res$usage_records[[1L]]$finish_reason, "length")
  expect_length(res$tool_attempts, 1L)
  expect_false(grepl("Nothing in", as.character(jsonlite::toJSON(res$messages_added))))
  for (second in list(bad, isolated_done("success"))) {
    x <- isolated_reader(list(bad, second, isolated_done()))
    res <- x$worker$run_isolated("read", "read")
    expect_identical(res$task_state$status, "blocked")
    expect_length(res$usage_records, 2L)
    expect_length(x$log$keys, 0L)
  }
})

test_that("recovery respects the existing allowance and provider boundaries", {
  for (options in list(list(max_turns = 2L), list(max_tool_calls = 0L),
                       list(direct_tool = "read"))) {
    x <- isolated_reader(list(isolated_batch("max_tokens"), isolated_batch()))
    r <- do.call(x$worker$run_isolated, c(list("read", "read"), options))
    expect_identical(r$task_state$status, "blocked")
    expect_length(r$usage_records, 1L)
    expect_length(x$log$keys, 0L)
  }
  for (reason in c("content_filter", "cancelled", "error", "incomplete", "refusal")) {
    x <- isolated_reader(list(isolated_batch(reason), isolated_batch()))
    r <- x$worker$run_isolated("read", "read")
    expect_length(r$usage_records, 1L)
    expect_length(x$log$keys, 0L)
    expect_identical(r$decision$reason, reason)
  }
})

test_that("a trusted rejection allows one explicit correction under the same limits", {
  x <- isolated_reader(list(isolated_done("unchecked"), isolated_batch(), isolated_done("ready")))
  check <- function(text) identical(text, "ready") && identical(x$log$keys, "ok")
  r <- x$worker$run_isolated("read", "read", max_tool_calls = 1L, verify = check,
                             repair_hint = "Check the evidence again.")
  expect_identical(r$text, "ready")
  expect_equal(r$task_state$budget$model_calls, 3)
  expect_equal(r$task_state$budget$tool_calls_started, 1)
  expect_identical(r$task_state$status, "completed")
  expect_error(x$worker$run_isolated("read", repair_hint = "again"), "verify")
  expect_error(x$worker$run_isolated("read", "read", verify = check,
                                     direct_tool = "read"), "direct_tool")
  for (verify in list(function(x) FALSE, function(x) NA, function(x) "yes",
                      function(x) stop("secret"))) {
    x <- isolated_reader(rep(list(isolated_done("unchecked")), 3))
    res <- x$worker$run_isolated("read", verify = verify, repair_hint = "retry")
    expect_identical(res$task_state$status, "blocked")
    expect_identical(res$text, "")
    expect_equal(res$task_state$budget$model_calls, if (identical(
      res$decision$reason, "verification_failed")) 2L else 1L)
    expect_false(grepl("secret", paste(capture.output(str(res$run_trace)), collapse = "")))
  }
  x <- isolated_reader(list(isolated_done()))
  r <- x$worker$run_isolated("read", verify = function(x) FALSE)
  expect_length(r$usage_records, 1L)
  expect_identical(r$decision$reason, "verification_failed")
})

test_that("empty output exhaustion can use one remaining reporting turn only", {
  empty <- list(text = "", finish_reason = "length")
  for (final in list(isolated_done(), empty, isolated_batch())) {
    x <- isolated_reader(list(isolated_batch(), empty, final))
    r <- x$worker$run_isolated("read", "read", max_turns = 6L)
    expect_identical(x$log$keys, "ok")
    expect_null(x$model$last_params$tools)
    expect_length(r$usage_records, 3L)
    expect_identical(r$task_state$status, if (identical(final, isolated_done())) {
      "completed"
    } else "blocked")
  }
  x <- isolated_reader(list(isolated_batch(), list(text = "partial", finish_reason = "length")))
  expect_identical(x$worker$run_isolated("read", "read")$decision$reason, "length")
})

test_that("late notices expire without changing the tool allowlist", {
  x <- isolated_reader(c(rep(list(isolated_batch()), 3L), list(isolated_done())))
  r <- x$worker$run_isolated("read", "read", max_turns = 5L, max_tool_calls = 4L)
  messages <- x$model$last_params$messages
  expect_match(tail(messages, 1)[[1]]$content, "including this one = 2. Tool starts left = 1")
  expect_equal(sum(vapply(messages, function(m) grepl("including this one", m$content), TRUE)), 1)
  expect_length(x$model$last_params$tools, 1L)
  expect_false(grepl("including this one", as.character(jsonlite::toJSON(r$messages_added))))
})

test_that("visible tool observations stay local to the isolated model requests", {
  batch <- isolated_batch()
  batch$text <- "Two labels overlap."
  batch$reasoning <- "private reasoning"
  x <- isolated_reader(list(batch, isolated_done(), isolated_done()))
  result <- x$worker$run_isolated("Review", "read")
  assistant <- function(messages) Filter(function(m) identical(m$role, "assistant"), messages)
  sent <- assistant(x$model$last_params$messages)[[1L]]
  expect_identical(sent$content, batch$text)
  expect_null(sent$reasoning)
  expect_null(sent$reasoning_content)
  expect_identical(assistant(result$messages_added)[[1L]]$content, "")
  x$worker$run_isolated("Next", "read")
  expect_length(assistant(x$model$last_params$messages), 0L)
  for (text in c("<think>private</think>", strrep("x", 1025))) {
    batch$text <- text
    x <- isolated_reader(list(batch, isolated_done()))
    x$worker$run_isolated("Review", "read")
    expect_identical(assistant(x$model$last_params$messages)[[1L]]$content, "")
  }
})

test_that("optional notes yield to evidence when input space is tight", {
  m <- MockModel$new()
  scope <- new_request_scope("bounded", m, NULL, list(context_window = 320L))
  messages <- list(list(role = "user", content = "Question"),
                   list(role = "assistant", content = ""),
                   list(role = "tool", content = "Evidence"))
  remember_tool_note(scope, 2L, strrep("abc ", 250L))
  req <- prepare_model_request(scope, m, list(messages = messages, max_tokens = 160L), "main", 1L)
  expect_identical(req$messages, messages)
  expect_true(scope$requests[[1L]]$sent)
  expect_gt(scope$requests[[1L]]$before_tokens, scope$requests[[1L]]$estimated_tokens)
})

test_that("tool notes are limited to the latest four visible observations", {
  scope <- new.env(parent = emptyenv())
  for (i in 1:10) remember_tool_note(scope, i, paste("note", i))
  expect_identical(names(scope$tool_notes), as.character(7:10))
})

test_that("an empty turn with pending work can take one fresh step before verification", {
  empty <- list(text = "", finish_reason = "length", usage = list(total_tokens = 9L))
  next_call <- isolated_batch(key = "second")
  next_call$tool_calls[[1L]]$id <- "r2"
  x <- isolated_reader(list(isolated_batch(), empty, function(params) {
    expect_length(params$tools, 1L)
    expect_match(tail(params$messages, 1L)[[1L]]$content, "one short new tool call")
    next_call
  }, isolated_done("[count] Two keys.")))
  out <- x$worker$run_isolated("read", "read", recover = TRUE, max_turns = 4L,
    checkpoint = function() if (identical(x$log$keys, c("ok", "second"))) "Two keys.",
    verify = function(t) verify_claims(t, c(count = "Two keys.")))
  expect_identical(out$text, "[count] Two keys.")
  expect_identical(x$log$keys, c("ok", "second"))
  expect_true(out$task_state$details$pending_work_retry)
  expect_equal(out$task_state$budget$model_calls, 4L)
  expect_length(out$usage_records, 4L)
  expect_equal(out$usage$total_tokens, 31L)
  expect_length(x$model$last_params$tools, 0L)
  expect_false(grepl("one short new", as.character(jsonlite::toJSON(out$messages_added))))
})

test_that("pending recovery cannot repeat an action, admit a batch or exceed limits", {
  empty <- list(text = "", finish_reason = "max_tokens")
  repeat_call <- isolated_batch()
  repeat_call$tool_calls[[1L]]$id <- "fresh"
  multi <- isolated_batch(key = "new")
  multi$tool_calls[[2L]] <- isolated_batch(key = "more")$tool_calls[[1L]]
  for (reply in list(repeat_call, multi, isolated_done("unaudited"), empty)) {
    x <- isolated_reader(list(isolated_batch(), empty, reply, isolated_done()))
    out <- x$worker$run_isolated("read", "read", recover = TRUE, max_turns = 6L,
        max_tool_calls = 4L, checkpoint = function() NULL, verify = function(t) TRUE)
    expect_identical(x$log$keys, "ok")
    expect_identical(out$text, "")
    expect_identical(out$task_state$status, "blocked")
    expect_length(out$usage_records, 3L)
  }
  for (opts in list(list(recover = FALSE), list(recover = TRUE, max_turns = 3L))) {
    x <- isolated_reader(list(isolated_batch(), empty, isolated_batch(key = "new")))
    out <- do.call(x$worker$run_isolated, c(list("read", "read", max_tool_calls = 2L,
      checkpoint = function() NULL, verify = function(t) TRUE), opts))
    expect_identical(x$log$keys, "ok")
    expect_false(out$task_state$details$pending_work_retry)
    expect_length(out$usage_records, 2L)
  }
})

test_that("a checkpoint ready after an empty turn closes actions before replacement", {
  state <- new.env(parent = emptyenv())
  state$ready <- FALSE
  x <- isolated_reader(list(function(params) {
    state$ready <- TRUE
    list(text = "", finish_reason = "length")
  }, isolated_done("done")))
  out <- x$worker$run_isolated("read", "read", recover = TRUE,
    checkpoint = function() if (state$ready) "done", verify = function(t) t == "done")
  expect_identical(out$text, "done")
  expect_length(x$log$keys, 0L)
  expect_null(x$model$last_params$tools)
})
