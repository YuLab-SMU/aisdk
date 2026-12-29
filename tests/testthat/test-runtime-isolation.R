# Inspect outgoing payloads at the transport boundary. No real HTTP.
capture_responses <- function(env = parent.frame()) {
  log <- new.env(parent = emptyenv())
  log$ids <- character()
  reply <- function(body) {
    log$ids <- c(log$ids, body$previous_response_id %||% "-")
    if (is.function(log$respond)) return(log$respond(length(log$ids)))
    list(id = paste0("r", length(log$ids)), status = "completed",
         output = list(list(type = "message", content = list(list(text = "ok")))))
  }
  testthat::local_mocked_bindings(
    post_to_api = function(url, headers, body, ...) reply(body),
    stream_responses_api = function(url, headers, body, callback, ...) {
      resp <- reply(body)
      callback(paste0("response.", resp$status), list(response = resp), FALSE)
      callback(NULL, NULL, TRUE)
    },
    .package = "aisdk", .env = env
  )
  log$model <- create_openai(api_key = "FAKE", responses_state_mode = "auto")$responses_model("gpt-5")
  log
}

test_that("Responses cursors belong to one session across sync and stream", {
  log <- capture_responses()
  a <- create_chat_session(model = log$model)
  b <- create_chat_session(model = log$model)
  a$send("first")
  b$send("other")
  sub_session_query(a, "child")
  a$send_stream("stream", function(...) NULL)
  b$reset_model_state()
  b$send("reset")
  a$send("continue")
  a$clear_history()
  a$send("new")
  expect_identical(log$ids, c("-", "-", "-", "r1", "-", "r4", "-"))
  expect_null(log$model$get_last_response_id())
})

test_that("failed sends do not publish tentative response IDs", {
  log <- capture_responses()
  s <- create_chat_session(model = log$model)
  fail <- create_hooks(on_generation_end = function(result) stop("end failed"))
  expect_error(s$send("first", hooks = fail), "end failed")
  expect_length(s$get_history(), 0L)
  s$send("kept")
  expect_error(s$send_stream("lost", function(...) NULL, hooks = fail), "end failed")
  s$send("again")
  expect_identical(log$ids, c("-", "-", "r2", "r2"))
  s$switch_model(log$model)
  s$send("changed")
  expect_identical(tail(log$ids, 1L), "-")
})

test_that("batch and eval samples leave direct model chains alone", {
  log <- capture_responses()
  m <- log$model
  generate_text(m, "standalone")
  generate_batch(c("one", "two"), model = m, concurrency = 1L)
  tasks <- lapply(c("a", "b"), function(x) eval_task(x, x, check = function(x) TRUE))
  expect_equal(run_eval_suite(tasks, model = m)$passed, 2)
  generate_text(m, "continue")
  expect_identical(log$ids, c("-", "-", "-", "-", "-", "r1"))
})

test_that("clearing history drops derived context but keeps deliberate memory", {
  s <- create_chat_session(model = MockModel$new())
  s$set_context_management_mode("basic")
  s$set_memory("pinned", "keep")
  state <- s$get_context_state()
  state$rolling_summary <- "synthetic-old-summary"
  state$compacted_message_count <- 4L
  state$transcript_segments <- list(list(summary = "synthetic-old-summary"))
  s$set_context_state(state)
  s$clear_history()
  s$append_message("user", "new")
  expect_false(any(grepl("synthetic-old-summary", s$assemble_messages()$system, fixed = TRUE)))
  expect_equal(s$get_context_state()$compacted_message_count, 0)
  expect_identical(s$get_memory("pinned"), "keep")
})

test_that("children rebind context tools, limit reads and write to local memory", {
  seen <- new.env(parent = emptyenv())
  model <- MockModel$new(list(function(params) {
    seen$names <- vapply(params$tools, function(x) x$name, character(1))
    call <- function(tool_name, ...) {
      execute_tool_calls(list(list(id = "a", name = tool_name, arguments = list(...))), params$tools)[[1]]
    }
    seen$note <- call("context_get", handle_id = "memory:note", detail = "full")
    seen$secret <- call("context_get", handle_id = "memory:secret", detail = "full")
    seen$peek <- call("object_peek", name = "private_value")
    seen$search <- call("context_search", query = "")
    seen$write <- call("memory_write", key = "note", value = "child")
    seen$after <- call("context_get", handle_id = "memory:note", detail = "full")
    list(text = "ok", finish_reason = "stop")
  }))
  # Even explicit context tools captured from a different session must be replaced.
  other <- ChatSession$new(memory = list(note = "foreign"))
  s <- ChatSession$new(model = model, tools = other$create_context_query_tools(),
                       memory = list(note = "parent", secret = "unlisted"))
  e <- s$get_envir()
  e$private_value <- 117L
  out <- sub_session_query(s, "take notes", context_handles = "memory:note")
  expect_true(out$success)
  expect_false("sub_session_query" %in% seen$names)
  expect_true(seen$secret$is_error)
  expect_true(seen$peek$is_error)
  expect_false(grepl("unlisted", seen$search$result, fixed = TRUE))
  expect_match(seen$note$result, "parent")
  expect_false(seen$write$is_error)
  expect_match(seen$after$result, "child")
  expect_identical(other$get_memory("note"), "foreign")
  expect_identical(s$get_memory("note"), "parent")
})

test_that("children inherit approvals and tool observers", {
  seen <- new.env(parent = emptyenv())
  seen$starts <- seen$runs <- seen$checks <- 0L
  x <- tool("count", "Count calls", z_empty_object(), function(args) {
    seen$runs <- seen$runs + 1L
    "ok"
  })
  request <- list(text = "", finish_reason = "tool_calls",
                  tool_calls = list(list(id = "c", name = "count", arguments = list())))
  answer <- list(text = "done", finish_reason = "stop")
  hooks <- create_hooks(
    on_tool_approval = function(tool, args) {
      seen$checks <- seen$checks + 1L
      FALSE
    },
    on_tool_start = function(...) seen$starts <- seen$starts + 1L
  )
  s <- create_chat_session(model = MockModel$new(list(request, answer)), tools = list(x), hooks = hooks)
  child <- sub_session_query(s, "denied")
  expect_false(child$success)
  expect_equal(seen$checks, 1L)
  expect_equal(seen$runs, 0L)
  expect_equal(seen$starts, 0L)
  hooks$hooks$on_tool_approval <- function(...) TRUE
  s$switch_model(MockModel$new(list(request, answer)))
  expect_true(s$sub_session_query("allowed")$success)
  expect_equal(seen$runs, 1L)
  expect_equal(seen$starts, 1L)
})

test_that("max_turns bounds actual calls including completion, unlike max_steps", {
  request <- list(text = "", finish_reason = "tool_calls",
                  tool_calls = list(list(id = "t", name = "count", arguments = list())))
  answer <- list(text = "must not be consumed", finish_reason = "stop")
  m <- MockModel$new(list(request, answer))
  s <- create_chat_session(model = m, tools = list(tool("count", "counter", function() "ok")))
  child <- sub_session_query(s, "one", max_turns = 1L)
  expect_equal(child$turns, 1L)
  expect_false(child$success)
  expect_identical(child$reason, "max_turns")
  expect_length(m$responses, 1L)
  expect_match(child$summary, "ok")
  expect_equal(sub_session_query(s, "next")$turns, 1L)
})

test_that("child deadlines and explicit budgets stop work before it starts", {
  m <- MockModel$new()
  m$add_response("unconsumed")
  s <- create_chat_session(model = m)
  expect_false(sub_session_query(s, "expired", timeout = 0)$success)
  expect_false(sub_session_query(s, "no budget", budget = list(max_model_calls = 0L))$success)
  expect_length(m$responses, 1)
  expect_true(sub_session_query(s, "metadata", budget = list(label = "custom"))$success)
})

test_that("a session chains tool continuations and drops a cursor on branch change", {
  log <- capture_responses()
  log$respond <- function(i) {
    output <- if (i == 1L) {
      list(type = "function_call", name = "count", arguments = "{}", call_id = "c1")
    } else {
      list(type = "message", content = list(list(text = "ok")))
    }
    list(id = paste0("r", i), status = "completed", output = list(output))
  }
  s <- create_chat_session(model = log$model, tools = list(tool("count", "counter", function() "ok")))
  result <- s$send("tools")
  expect_length(result$all_tool_results, 1)
  s$send("same branch")
  s$set_metadata("console_branch_id", "other")
  s$send("other branch")
  expect_identical(log$ids, c("-", "r1", "r2", "-"))
})

test_that("an incomplete Responses stream cannot seed the next turn", {
  log <- capture_responses()
  log$respond <- function(i) {
    list(id = "unfinished", status = "incomplete", output = list())
  }
  s <- create_chat_session(model = log$model)
  partial <- s$send_stream("stream", callback = function(...) NULL)
  expect_identical(partial$finish_reason, "incomplete")
  expect_identical(partial$task_state$status, "blocked")
  log$respond <- NULL
  s$send("resume")
  expect_identical(log$ids, c("-", "-"))
})

test_that("child budgets are enforced in the middle of a batch and on model errors", {
  seen <- new.env(parent = emptyenv())
  seen$calls <- 0
  count <- tool("count", "counter", function() {
    seen$calls <- seen$calls + 1L
    "saved"
  })
  request <- list(text = "", finish_reason = "tool_calls",
                  tool_calls = lapply(letters[1:3], function(id) {
                    list(id = id, name = "count", arguments = list())
                  }))
  m <- MockModel$new(list(request, request, function(params) stop("API failure")))
  s <- create_chat_session(model = m, tools = list(count))
  expect_equal(sub_session_query(s, "none", max_turns = 0L)$turns, 0L)
  out <- sub_session_query(s, "batch", budget = list(max_tool_calls = 1L))
  expect_identical(out$reason, "max_tool_calls")
  expect_equal(seen$calls, 1L)
  out <- sub_session_query(s, "one request", budget = list(max_model_calls = 1L))
  expect_identical(out$reason, "max_model_calls")
  expect_equal(out$turns, 1L)
  expect_length(m$responses, 1L)
  failed <- sub_session_query(s, "fail")
  expect_false(failed$success)
  expect_equal(failed$turns, 1L)
})

test_that("per-turn approval governs nested child tools and is scoped to that turn", {
  log <- new.env(parent = emptyenv())
  log$runs <- 0L
  log$checked <- character()
  count <- tool("count", "counter", function() {
    log$runs <- log$runs + 1L
    "ok"
  })
  m <- MockModel$new()
  m$add_response(tool_calls = list(list(
    id = "sub", name = "sub_session_query", arguments = list(task = "nested")
  )))
  m$add_response(tool_calls = list(list(id = "child", name = "count", arguments = list())))
  m$add_response("parent answer")
  s <- create_chat_session(model = m, tools = list(count))
  s$set_context_management_mode("adaptive")
  s$send("parent", hooks = create_hooks(on_tool_approval = function(t, args) {
    log$checked <- c(log$checked, t$name)
    t$name != "count"
  }))
  expect_identical(log$checked, c("sub_session_query", "count"))
  expect_identical(s$get_context_state()$sub_sessions[[1]]$reason, "tool_denied")
  expect_equal(log$runs, 0L)
  m$add_response(tool_calls = list(list(id = "next", name = "count", arguments = list())))
  m$add_response("done")
  expect_true(s$sub_session_query("next")$success)
  expect_equal(log$runs, 1L)
})

test_that("child rebinding honors tools explicitly excluded by the parent", {
  log <- new.env(parent = emptyenv())
  m <- MockModel$new(list(function(params) {
    log$names <- vapply(params$tools, function(t) t$name, "")
    list(text = "ok", finish_reason = "stop")
  }))
  tools <- create_context_query_tools(ChatSession$new())
  note <- tools[[which(vapply(tools, function(t) t$name == "memory_write", TRUE))]]
  note$meta <- list(delegatable = FALSE)
  custom <- tool("private", "internal", function() "ok", meta = list(delegatable = FALSE))
  session <- create_chat_session(model = m, tools = list(note, custom))
  expect_true(sub_session_query(session, "inspect")$success)
  expect_false(any(c("private", "sub_session_query", "memory_write") %in% log$names))
  expect_true("context_search" %in% log$names)
})

test_that("children exclude local execution and file-write tools by default and report usage on error", {
  log <- new.env(parent = emptyenv())
  m <- MockModel$new(list(
    function(params) {
      log$names <- vapply(params$tools, function(t) t$name, "")
      list(text = "ok", finish_reason = "stop")
    },
    function(params) stop("API exploded")
  ))
  tools <- list(
    tool("execute_r_code_local", "local eval", function() "bad"),
    tool("write_file", "write", function() "bad"),
    tool("safe_reader", "read", function() "ok")
  )
  s <- create_chat_session(model = m, tools = tools)
  expect_true(sub_session_query(s, "check tools")$success)
  expect_true("safe_reader" %in% log$names)
  expect_false(any(c("execute_r_code_local", "write_file") %in% log$names))

  failed <- sub_session_query(s, "trigger error")
  expect_false(failed$success)
  expect_equal(failed$usage_coverage$model_calls, 1L)
  expect_equal(failed$usage_coverage$known_calls, 0L)
})

test_that("child max_tool_calls applies across explicitly delegated agents and validates handle inputs", {
  seen <- new.env(parent = emptyenv())
  seen$inner <- 0L
  inner_tool <- tool("inner", "Inner tool", function() {
    seen$inner <- seen$inner + 1L
    "inner-ok"
  })
  delegate_model <- MockModel$new(list(
    list(text = "", finish_reason = "tool_calls",
         tool_calls = list(list(id = "i1", name = "inner", arguments = list()))),
    list(text = "done", finish_reason = "stop")
  ))
  delegate <- create_agent("helper", "help", model = delegate_model, tools = list(inner_tool))$as_tool()
  delegate$meta <- list(delegatable = TRUE)
  parent_model <- MockModel$new(list(
    list(text = "", finish_reason = "tool_calls",
         tool_calls = list(list(id = "d1", name = delegate$name, arguments = list(task = "go")))),
    list(text = "", finish_reason = "tool_calls",
         tool_calls = list(list(id = "d2", name = delegate$name, arguments = list(task = "again"))))
  ))
  s <- create_chat_session(model = parent_model, tools = list(delegate))
  out <- sub_session_query(s, "run", budget = list(max_tool_calls = 1L))
  expect_equal(seen$inner, 0L)
  expect_false(out$success)
  expect_identical(out$reason, "max_tool_calls")

  expect_error(context_get(s, NA_character_), "non-empty string")
  expect_error(context_get(s, NULL), "non-empty string")
  child_tools <- aisdk:::context_tools_for(create_chat_session(), parent = s, shared = list())
  peek <- find_tool(child_tools, "object_peek")
  expect_error(peek$run(list(name = NA_character_)), "Invalid child object name")
})

test_that("direct Responses model does not advance cursor on incomplete or failed responses", {
  log <- capture_responses()
  log$respond <- function(i) {
    if (i == 1L) {
      return(list(id = "r1", status = "completed",
                  output = list(list(type = "message", content = list(list(text = "ok"))))))
    }
    if (i == 2L) {
      return(list(id = "r2_inc", status = "incomplete",
                  output = list(list(type = "message", content = list(list(text = "cut"))))))
    }
    list(id = "r3", status = "completed",
         output = list(list(type = "message", content = list(list(text = "recovered")))))
  }
  m <- log$model
  generate_text(m, "one")
  expect_identical(m$get_last_response_id(), "r1")
  cut <- generate_text(m, "two")
  expect_identical(cut$task_state$status, "blocked")
  expect_identical(m$get_last_response_id(), "r1")
  generate_text(m, "three")
  expect_identical(log$ids, c("-", "r1", "r1"))
})

test_that("apply_fork_safe_http_options leaves parent requests untouched and isolates forked workers", {
  fork_state <- getFromNamespace(".aisdk_http_fork_state", "aisdk")
  old_owner <- fork_state$owner_pid
  on.exit(fork_state$owner_pid <- old_owner, add = TRUE)

  req <- httr2::request("https://example.test/v1/chat/completions")
  fork_state$owner_pid <- Sys.getpid()
  parent_req <- aisdk:::apply_fork_safe_http_options(req)
  expect_null(parent_req$options$fresh_connect)
  expect_null(parent_req$options$forbid_reuse)

  # Simulate a forked worker with a different PID from the parent pool owner.
  fork_state$owner_pid <- Sys.getpid() + 999999L
  child_req <- aisdk:::apply_fork_safe_http_options(req)
  expect_true(isTRUE(child_req$options$fresh_connect))
  expect_true(isTRUE(child_req$options$forbid_reuse))
})

test_that("package load initializes fork owner PID and direct mclapply workers isolate HTTP sockets", {
  fork_state <- getFromNamespace(".aisdk_http_fork_state", "aisdk")
  expect_identical(fork_state$owner_pid, Sys.getpid())

  # Nested generate_batch inside a simulated fork must not overwrite ancestor owner_pid.
  old_owner <- fork_state$owner_pid
  on.exit(fork_state$owner_pid <- old_owner, add = TRUE)
  ancestor_pid <- Sys.getpid() + 999999L
  fork_state$owner_pid <- ancestor_pid
  m <- MockModel$new()
  out <- generate_batch(c("a", "b"), model = m, concurrency = 2L)
  expect_length(out, 2L)
  expect_identical(fork_state$owner_pid, ancestor_pid)

  # Direct parallel::mclapply() without generate_batch() still isolates sockets.
  skip_on_os("windows")
  skip_if_not_installed("parallel")
  fork_state$owner_pid <- Sys.getpid()
  worker_flags <- parallel::mclapply(1:2, function(i) {
    req <- aisdk:::apply_fork_safe_http_options(
      httr2::request("http://127.0.0.1:9/v1/chat/completions")
    )
    list(
      pid = Sys.getpid(),
      fresh = isTRUE(req$options$fresh_connect),
      no_reuse = isTRUE(req$options$forbid_reuse)
    )
  }, mc.cores = 2L)
  expect_true(all(vapply(worker_flags, function(x) {
    x$pid != Sys.getpid() && isTRUE(x$fresh) && isTRUE(x$no_reuse)
  }, logical(1))))
})

test_that("isolated agents get only the requested task and a fresh response cursor", {
  log <- capture_responses()
  generate_text(log$model, "direct")
  worker <- create_agent("review", "Review", model = log$model)
  worker$run_isolated("first")
  worker$run_isolated("second")
  generate_text(log$model, "continue")
  expect_identical(log$ids, c("-", "-", "-", "r1"))
})

test_that("standalone tasks require both host permission and a tool opt-in", {
  state <- new.env(parent = emptyenv())
  state$n <- 0L
  count <- tool("count", "Count", z_empty_object(), function(args) {
    expect_identical(parent.env(args$.envir), baseenv())
    expect_false(exists("local_note", args$.envir, inherits = FALSE))
    args$.envir$local_note <- "private"
    state$n <- state$n + 1L
    "ok"
  }, meta = list(delegatable = TRUE, defer = TRUE))
  other <- tool("other", "internal", z_empty_object(), function() stop("unreachable"))
  request <- list(text = "", finish_reason = "tool_calls", tool_calls = list(
    list(id = "c1", name = "count", arguments = list()),
    list(id = "c2", name = "count", arguments = list())))
  m <- MockModel$new()
  worker <- create_agent("review", "Review", model = m, tools = list(count, other))
  expect_error(worker$run_isolated("x", "other"), "opt in")
  expect_error(worker$run_isolated("x", "missing"), "known tool")
  expect_error(worker$run_isolated("x", max_turns = Inf), "limits")
  expect_error(worker$run_isolated("x", timeout = NA_real_), "timeout")
  expect_error(worker$run_isolated(" "), "non-empty")
  expect_null(m$last_params)
  expect_identical(worker$run_isolated("x", max_turns = 0)$task_state$status, "blocked")
  expect_null(m$last_params)
  worker$run_isolated("x")
  expect_length(m$last_params$tools, 0)
  withr::local_options(list(aisdk.tool_discovery = list(max_tokens = 0)))
  for (i in 1:2) {
    m$responses <- list(request)
    res <- worker$run_isolated("x", "count", max_tool_calls = 1L)
    expect_equal(state$n, i)
    expect_equal(res$task_state$budget$tool_calls_started, 1L)
    expect_identical(res$task_state$status, "blocked")
    expect_identical(res$decision$reason, "max_tool_calls")
  }
  m$responses <- list(request)
  res <- worker$run_isolated("x", "count", max_turns = 1L)
  expect_equal(res$usage_coverage$model_calls, 1)
  expect_identical(res$task_state$status, "blocked")
})

test_that("registry tools do not present incomplete output as a successful delegation", {
  m <- MockModel$new(list(list(text = "partial", finish_reason = "length")))
  a <- create_agent("review", "Review", model = m)
  t <- create_agent_registry(list(a))$generate_delegate_tools()[[1L]]
  expect_error(t$run(list(task = "x")), "Delegated task stopped")
  expect_false(t$meta$delegatable)
})

test_that("direct answers need one exact, successful, validated execution", {
  state <- new.env()
  state$n <- 0L
  fetch <- tool("lookup", "lookup", z_object(key = z_string()), function(key) {
    state$n <- state$n + 1L
    if (key == "fail") stop("private")
    if (key == "list") return(list(answer = 5))
    "005"
  }, meta = list(delegatable = TRUE))
  call <- function(key = "ok", name = "lookup") {
    list(name = name, id = "one", arguments = list(key = key))
  }
  run <- function(calls) {
    m <- MockModel$new(list(list(text = "wrong guess", tool_calls = calls, finish_reason = "stop")))
    worker <- create_agent("fetcher", "fetch", model = m, tools = list(fetch))
    worker$run_isolated("look up", "lookup", direct_tool = "lookup")
  }
  res <- run(list(call()))
  expect_identical(res$text, "005")
  expect_identical(res$task_state$status, "completed")
  expect_equal(res$usage_coverage$model_calls, 1L)
  expect_equal(res$task_state$budget$tool_calls_started, 1L)
  extra <- call()
  extra$arguments$undeclared <- "bad"
  for (bad in list(NULL, list(call(5)), list(extra), list(call(name = "look_up")), list(call(), call()))) {
    res <- run(bad)
    expect_identical(res$task_state$status, "blocked")
    expect_equal(res$task_state$budget$tool_calls_started, 0L)
  }
  expect_identical(state$n, 1L)
  expect_identical(run(list(call("fail")))$task_state$status, "blocked")
  expect_identical(run(list(call("list")))$task_state$status, "blocked")
  expect_identical(state$n, 3L)
})

test_that("isolated tools validate nested inputs and ignore tool examples in prose", {
  state <- new.env()
  state$n <- 0L
  schema <- z_object(rows = z_array(z_object(x = z_number())))
  read <- tool("read_rows", "Read rows", schema, function(rows) {
    state$n <- state$n + 1L
    "ok"
  }, meta = list(delegatable = TRUE))
  run <- function(args = NULL, text = "") {
    calls <- if (!is.null(args)) list(list(id = "t", name = "read_rows", arguments = args))
    m <- MockModel$new(list(list(text = text, tool_calls = calls, finish_reason = "stop")))
    worker <- create_agent("reader", "read", model = m, tools = list(read))
    worker$run_isolated("Read rows", "read_rows", direct_tool = "read_rows")
  }
  for (bad in list(list(rows = list(list(x = 1, extra = 2))),
                   list(rows = list(list(x = 1, x = 2))),
                   list(rows = list(named = list(x = 1))),
                   list(rows = list(list(x = Inf))),
                   '{"rows":[{"x":1}]')) {
    result <- run(bad)
    expect_identical(result$task_state$status, "blocked")
    expect_equal(result$task_state$budget$tool_calls_started, 0)
  }
  quoted <- '<tool_call>{"name":"read_rows","arguments":{"rows":[{"x":1}]}}</tool_call>'
  expect_identical(run(text = quoted)$task_state$status, "blocked")
  expect_identical(state$n, 0L)
  expect_identical(run('{"rows":[{"x":1}]}')$text, "ok")
  expect_identical(state$n, 1L)
})

test_that("tool payloads are parsed as text even when they name a JSON file", {
  file <- withr::local_tempfile()
  writeLines('{"name":"read_rows","arguments":{"rows":[{"x":1}]}}', file)
  expect_length(parse_tool_call_json_payload(file), 0L)
  expect_length(parse_tool_arguments(file), 0L)
})

test_that("failed agent turns do not publish partial or stale results to shared memory", {
  for (stream in c(TRUE, FALSE)) {
    m <- MockModel$new(list(list(text = "partial", finish_reason = "length")))
    s <- create_shared_session(model = m)
    s$set_memory("agent_reader_last_result", "old")
    a <- create_agent("reader", "Read", model = m)
    if (stream) {
      a$stream("read", callback = function(...) NULL, session = s, model = m)
    } else {
      a$run("read", session = s, model = m)
    }
    expect_identical(s$get_memory("agent_reader_last_status"), "blocked")
    expect_null(s$get_memory("agent_reader_last_result"))
  }
})
