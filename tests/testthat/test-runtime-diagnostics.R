test_that("internal IDs and retry jitter leave R's statistical RNG untouched", {
  withr::local_seed(519)
  expected <- stats::runif(5)
  set.seed(519)
  s <- create_chat_session(model = MockModel$new(), hooks = create_telemetry(emit = FALSE)$as_hooks())
  out <- s$send("hello")
  s$send_stream("next", function(...) NULL)
  root <- withr::local_tempdir()
  session_append_event(s, "custom", list(n = 1), startup_dir = root)
  session_fork_branch(s)
  jitter_unit()
  expect_identical(stats::runif(5), expected)
  expect_equal(length(unique(replicate(1000, runtime_id("run_")))), 1000L)
})

test_that("a fresh process gets no random seed until a tool deliberately draws", {
  withr::local_preserve_seed()
  if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
    rm(".Random.seed", envir = .GlobalEnv)
  }
  generate_text(MockModel$new(), "hello")
  expect_false(exists(".Random.seed", .GlobalEnv, inherits = FALSE))
  set.seed(519)
  expected <- stats::runif(4)
  set.seed(519)
  draw <- tool("draw", "sample", function() stats::runif(1))
  m <- MockModel$new()
  m$add_response(tool_calls = list(list(id = "t", name = "draw", arguments = list())))
  m$add_response("done")
  out <- generate_text(m, "sample", tools = list(draw))
  expect_identical(out$all_tool_results[[1]]$raw_result, expected[1])
  expect_identical(stats::runif(3), expected[-1])
})

test_that("diagnostics keep metrics and IDs without prompt, tool, or result content", {
  marker <- "synthetic_marker_X817"
  contains <- function(x) any(grepl(marker, capture.output(dput(x)), fixed = TRUE))
  root <- withr::local_tempdir()
  m <- MockModel$new()
  m$add_response(tool_calls = list(list(id = "t", name = "readback", arguments = list(value = marker))))
  m$add_response(marker)
  tel <- create_telemetry(emit = FALSE)
  hooks <- tel$as_hooks()
  echo <- tool("readback", "test", function(value) value)
  s <- create_chat_session(model = m, tools = list(echo), hooks = hooks)
  out <- s$send(marker)
  expect_identical(out$text, marker)
  expect_identical(s$get_last_response(), marker)
  expect_false(contains(out$run_trace))
  expect_false(contains(tel$get_events()))
  expect_true(length(out$run_trace$events) > 0)
  session_append_event(s, "tool_call", out$all_tool_calls[[1]], startup_dir = root)
  session_append_event(s, "tool_result", out$all_tool_results[[1]], startup_dir = root)
  session_append_event(s, "task_state", out$task_state, startup_dir = root)
  expect_false(contains(session_read_events(s, startup_dir = root)))
  path <- file.path(root, "session.rds")
  s$save(path)
  data <- readRDS(path)
  expect_false(contains(data$task_state))
  expect_true(contains(data$history))
  console <- new.env(parent = emptyenv())
  console$record_tool_start <- function(name, arguments) console$start <- arguments
  console$record_tool_result <- function(name, result, success, raw_result) {
    console$end <- list(result, raw_result)
  }
  withr::local_options(aisdk.console_app_state = console)
  logs <- capture.output({
    messages <- capture.output({
      cli_tool_start("readback", list(x = marker))
      cli_tool_result("readback", marker)
    }, type = "message")
  })
  expect_true(length(console$start) > 0 && length(console$end) > 0)
  expect_false(contains(list(logs, messages, console$start, console$end)))
  withr::local_options(aisdk.diagnostics.include_content = TRUE)
  hooks$trigger_tool_start(echo, list(x = marker))
  expect_true(contains(tel$get_events()))
})

test_that("cli_tool_result preserves invalid-argument metadata and R diagnostic attributes under redaction", {
  marker <- "secret_body_marker_991"
  console <- new.env(parent = emptyenv())
  console$record_tool_result <- function(name, result, success, raw_result) {
    console$seen <- list(result = result, success = success, raw_result = raw_result)
  }
  withr::local_options(
    aisdk.diagnostics.include_content = FALSE,
    aisdk.console_app_state = console,
    aisdk.tool_log_mode = "compact"
  )

  raw_invalid <- list(error = TRUE, error_type = "invalid_tool_arguments", received_arguments = list(x = marker))
  msgs <- capture.output(
    cli_tool_result("r_eval", paste("Error:", marker), success = FALSE, raw_result = raw_invalid),
    type = "message"
  )
  expect_identical(console$seen$raw_result$error_type, "invalid_tool_arguments")
  expect_false(any(grepl(marker, capture.output(dput(list(msgs, console$seen))), fixed = TRUE)))

  raw_r <- structure(paste("Result:", marker), aisdk_messages = "heads up", aisdk_warnings = "careful")
  cli_tool_result("execute_r_code", raw_r, success = TRUE, raw_result = raw_r)
  expect_identical(attr(console$seen$raw_result, "aisdk_messages", exact = TRUE), "heads up")
  expect_identical(attr(console$seen$raw_result, "aisdk_warnings", exact = TRUE), "careful")
  expect_false(grepl(marker, console$seen$raw_result, fixed = TRUE))
})
