get_fixture <- function(name, resource = name, ...) {
  force(name)
  meta <- utils::modifyList(
    list(transport = "http_get", read_only = TRUE, concurrency_safe = TRUE,
         idempotent = TRUE, resource_id = resource),
    list(...)
  )
  tool(name, "read", z_object(q = z_string("id")),
       function(q) paste0("https://example.test/", name, "/", q), meta = meta)
}

get_calls <- function(ids) {
  lapply(ids, function(id) list(id = id, name = id, arguments = list(q = "ok")))
}

# A deterministic stand-in for curl. Each queued read lives until its
# completion is collected. The benchmark also exercises the real transport.
local_get_queue <- function(fail = NULL, env = parent.frame()) {
  log <- new.env(parent = emptyenv())
  log$active <- log$peak <- 0L
  log$events <- character()
  testthat::local_mocked_bindings(
    submit_tool_get = function(request, pool, state) {
      id <- strsplit(request$url, "/", fixed = TRUE)[[1]][4]
      log$events <- c(log$events, paste0("+", id))
      log$active <- log$active + 1L
      log$peak <- max(log$active, log$peak)
      function() {
        log$events <- c(log$events, paste0("-", id))
        log$active <- log$active - 1L
        if (identical(id, fail)) stop("request failed")
        id
      }
    },
    .package = "aisdk", .env = env
  )
  log
}

test_that("only adjacent explicitly independent GETs overlap and writes stay ordered", {
  queue <- local_get_queue()
  a <- get_fixture("a")
  b <- get_fixture("b")
  write <- tool("write", "write", function(args) {
    expect_equal(queue$active, 0L)
    queue$events <- c(queue$events, "write")
    "done"
  })
  ids <- c("a", "b", "write", "b", "a")
  calls <- get_calls(ids)
  serial <- execute_tool_calls(calls, list(a, b, write))
  expect_equal(queue$peak, 1L)
  queue$events <- character()
  withr::local_options(aisdk.tool_concurrency = 2L)
  parallel <- execute_tool_calls(calls, list(a, b, write))
  expect_identical(parallel, serial)
  expect_identical(queue$events, c("+a", "+b", "-a", "-b", "write", "+b", "+a", "-b", "-a"))
  expect_equal(queue$active, 0L)
  expect_equal(queue$peak, 2L)
  expect_equal(a$run(list(q = "ok")), "a")
})

test_that("shared resources, R callbacks, wrappers and missing safety declarations stay serial", {
  withr::local_options(aisdk.tool_concurrency = 3L)
  queue <- local_get_queue()
  a <- get_fixture("a")
  unsafe <- list(get_fixture("b", resource = "a"), get_fixture("b", resource = ""),
                 get_fixture("b", read_only = FALSE), get_fixture("b", concurrency_safe = NULL),
                 get_fixture("b", idempotent = FALSE), cache_tool(get_fixture("b")))
  b <- get_fixture("b")
  b$layer <- "computer"
  unsafe <- c(unsafe, list(b))
  for (other in unsafe) {
    results <- execute_tool_calls(get_calls(c("a", "b")), list(a, other))
    expect_equal(vapply(results, function(r) r$raw_result, ""), c("a", "b"))
    expect_equal(queue$peak, 1L)
  }
  state <- new.env(parent = emptyenv())
  ordinary <- tool("b", "mutable", function(args) {
    args$.envir$n <- 1L
    expect_equal(queue$active, 0L)
    "local"
  }, meta = list(read_only = TRUE, concurrency_safe = TRUE, idempotent = TRUE, resource_id = "b"))
  out <- execute_tool_calls(get_calls(c("a", "b")), list(a, ordinary), envir = state)
  expect_identical(state$n, 1L)
  expect_equal(out[[2]]$raw_result, "local")
})

test_that("each call passes validation, approval and budget before being queued", {
  withr::local_options(aisdk.tool_concurrency = 3L)
  log <- local_get_queue()
  calls <- get_calls(letters[1:4])
  tools <- lapply(letters[1:4], get_fixture)
  hooks <- create_hooks(on_tool_approval = function(t, args) {
    log$approved <- c(log$approved, t$name)
    t$name != "b"
  }, on_tool_end = function(t, result) log$ended <- c(log$ended, t$name))
  deny <- execute_tool_calls(calls, tools, hooks)
  expect_identical(log$events, c("+a", "-a"))
  expect_identical(log$approved, c("a", "b"))
  expect_identical(log$ended, c("a", "b"))
  expect_identical(vapply(deny, function(t) t$status, ""),
                   c("succeeded", "denied", "not_started", "not_started"))
  state <- new_tool_dispatch(list(deadline = Inf, max_tool_calls = 1L))
  calls[[1]]$arguments <- list()
  out <- dispatch_tool_calls(calls, tools, state = state)
  expect_identical(vapply(out, function(t) t$status, ""),
                   c("invalid_arguments", "succeeded", "not_started", "not_started"))
  expect_identical(log$events, c("+a", "-a", "+b", "-b"))
  expect_equal(state$started, 1L)
  expect_identical(state$stop_reason, "max_tool_calls")
  expect_length(state$records, 4L)
})

test_that("failure stops new work and preserves in-flight results and history without replay", {
  withr::local_options(aisdk.tool_concurrency = 2L)
  queue <- local_get_queue(fail = "a")
  tools <- lapply(letters[1:4], get_fixture, cancel_on_error = TRUE)
  m <- MockModel$new(list(list(text = "", tool_calls = get_calls(letters[1:4]), finish_reason = "tool_calls")))
  out <- stream_text(m, "read", tools = tools, on_event = function(...) NULL)
  expect_identical(queue$events, c("+a", "+b", "-a", "-b"))
  expect_equal(queue$active, 0L)
  expect_identical(out$decision$reason, "tool_error")
  expect_identical(vapply(out$tool_attempts, function(t) t$status, ""),
                   c("failed", "succeeded", "not_started", "not_started"))
  expect_equal(out$task_state$budget$tool_calls_started, 2L)
  results <- Filter(function(e) e$type == "tool_result", out$stream_events)
  expect_identical(vapply(results, function(e) e$tool_call_id, ""), letters[1:4])
  history <- Filter(function(m) m$role == "tool", out$messages_added)
  expect_identical(vapply(history, function(m) m$tool_call_id, ""), letters[1:4])
})

test_that("GET contracts reject other protocols and result caps keep the full R value", {
  get <- tool("get", "invalid", function() "file:///private", meta = list(transport = "http_get"))
  expect_error(get$run(list()), "HTTP")
  t <- tool("read", "text", function() strrep("x", 900), meta = list(max_result_chars = 160))
  m <- MockModel$new(list(list(text = "", tool_calls = get_calls("read"), finish_reason = "tool_calls")))
  out <- generate_text(m, "test", tools = list(t))
  expect_equal(nchar(out$all_tool_results[[1]]$raw_result), 900L)
  expect_lte(nchar(out$all_tool_results[[1]]$model_result), 160L)
  expect_match(out$all_tool_results[[1]]$model_result, "handle_id=result:")
})

test_that("a private pool cancels pending handles on deadline without issuing a retry", {
  pool <- curl::new_pool()
  on.exit(close_tool_pool(pool), add = TRUE)
  state <- new_tool_dispatch(list(deadline = 0, max_tool_calls = Inf))
  # No network I/O. The deadline already expired before the first poll.
  wait <- submit_tool_get(tool_get_request("http://127.0.0.1:1/"), pool, state)
  expect_length(curl::multi_list(pool), 1L)
  expect_error(wait(), class = "aisdk_tool_timeout")
  expect_identical(state$stop_reason, "timeout")
  close_tool_pool(pool)
  expect_length(curl::multi_list(pool), 0L)
  expect_error(tool_get_request("https://example.test", timeout = 0), "positive")
})

test_that("the worker bound is enforced, including after a failed builder", {
  withr::local_options(aisdk.tool_concurrency = 2L)
  log <- local_get_queue()
  tools <- lapply(letters[1:5], get_fixture)
  x <- execute_tool_calls(get_calls(letters[1:5]), tools)
  expect_equal(log$peak, 2L)
  expect_equal(log$active, 0L)
  expect_identical(vapply(x, function(r) r$id, ""), letters[1:5])
  log$events <- character()
  tools[[1]] <- tool("a", "fail", function() stop("invalid URL input"),
                     meta = c(tools[[1]]$meta, list(cancel_on_error = TRUE)))
  y <- execute_tool_calls(get_calls(letters[1:3]), tools)
  expect_length(log$events, 0L)
  expect_identical(vapply(y, function(r) r$status, ""), c("failed", "not_started", "not_started"))
  expect_match(y[[1]]$reason, "invalid URL input")
})

test_that("an interrupt records unknown outcomes and stops further scheduling", {
  withr::local_options(aisdk.tool_concurrency = 2L)
  testthat::local_mocked_bindings(
    submit_tool_get = function(...) function() {
      stop(structure(list(message = "cancelled", call = NULL), class = c("interrupt", "condition")))
    }, .package = "aisdk"
  )
  err <- tryCatch(execute_tool_calls(get_calls(letters[1:3]), lapply(letters[1:3], get_fixture)),
                  interrupt = identity)
  expect_s3_class(err, "interrupt")
  expect_identical(vapply(attr(err, "tool_attempts"), function(x) x$status, ""),
                   c("unknown", "unknown", "not_started"))
})

test_that("GET request builder validates headers and control characters", {
  expect_error(tool_get_request("https://example.test/ok\r\nX-Bad: 1"), "HTTP")
  expect_error(tool_get_request(list(url = "https://example.test", headers = c("unnamed"))), "headers")
  expect_error(tool_get_request(list(url = "https://example.test", headers = list(Accept = "a\r\nb"))), "headers")
  expect_error(tool_get_request(list(url = "https://example.test", headers = c(Accept = NA_character_))), "headers")
  req <- tool_get_request(list(url = "https://example.test/data", headers = c(Accept = "application/json")))
  expect_identical(req$url, "https://example.test/data")
})

test_that("per-tool GET timeout without session deadline or cancel_on_error does not abort subsequent tools", {
  withr::local_options(aisdk.tool_concurrency = 1L)
  testthat::local_mocked_bindings(
    submit_tool_get = function(request, pool, state) {
      if (grepl("/a/", request$url, fixed = TRUE)) {
        function() rlang::abort("GET deadline exceeded.", class = "aisdk_tool_timeout")
      } else {
        function() "b-ok"
      }
    },
    .package = "aisdk"
  )
  tools <- list(get_fixture("a", cancel_on_error = FALSE), get_fixture("b", cancel_on_error = FALSE))
  out <- execute_tool_calls(get_calls(c("a", "b")), tools)
  expect_identical(vapply(out, function(r) r$status, ""), c("unknown", "succeeded"))
  expect_identical(out[[2]]$raw_result, "b-ok")
})

test_that("submit_tool_get marks UTF-8 responses and distinguishes connection failure from timeout", {
  pool <- curl::new_pool()
  on.exit(close_tool_pool(pool), add = TRUE)
  testthat::local_mocked_bindings(
    curl_fetch_multi = function(url, done = NULL, fail = NULL, pool = NULL, handle = NULL) {
      if (grepl("utf8", url, fixed = TRUE)) {
        done(list(status_code = 200L, content = charToRaw("\u6c14\u8c61\u7ad9")))
      } else {
        fail("Could not connect to server")
      }
    },
    .package = "curl"
  )
  state <- new_tool_dispatch()
  text <- submit_tool_get(tool_get_request("https://example.test/utf8"), pool, state)()
  expect_identical(text, "\u6c14\u8c61\u7ad9")
  expect_identical(Encoding(text), "UTF-8")

  wait <- submit_tool_get(tool_get_request("https://example.test/fail", timeout = 0.001), pool, state)
  Sys.sleep(0.01)
  err <- tryCatch(wait(), error = identity)
  expect_false(inherits(err, "aisdk_tool_timeout"))
  expect_match(conditionMessage(err), "Could not connect")
  expect_null(state$stop_reason)
})

test_that("concurrent GET pools cap per-host connections via aisdk.tool_host_concurrency", {
  expect_equal(aisdk:::tool_host_concurrency(), 6L)
  withr::with_options(list(aisdk.tool_host_concurrency = 3L), {
    expect_equal(aisdk:::tool_host_concurrency(), 3L)
  })
  withr::with_options(list(aisdk.tool_host_concurrency = 99L), {
    expect_equal(aisdk:::tool_host_concurrency(), 16L)
  })
  withr::with_options(list(aisdk.tool_host_concurrency = 0L), {
    expect_equal(aisdk:::tool_host_concurrency(), 6L)
  })

  seen_pool <- new.env(parent = emptyenv())
  real_new_pool <- curl::new_pool
  withr::local_options(aisdk.tool_concurrency = 10L, aisdk.tool_host_concurrency = 4L)
  local_get_queue()
  testthat::local_mocked_bindings(
    new_pool = function(total_con = 100, host_con = 6, multiplex = TRUE) {
      seen_pool$total_con <- total_con
      seen_pool$host_con <- host_con
      real_new_pool(total_con = total_con, host_con = host_con, multiplex = multiplex)
    },
    .package = "curl"
  )
  ids <- paste0("t", seq_len(10))
  out <- execute_tool_calls(get_calls(ids), lapply(ids, get_fixture))
  expect_equal(seen_pool$total_con, 10L)
  expect_equal(seen_pool$host_con, 4L)
  expect_true(all(vapply(out, function(r) identical(r$status, "succeeded"), logical(1))))
})
