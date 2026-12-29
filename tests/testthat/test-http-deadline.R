test_that("a total timeout covers retries and endpoint changes", {
  state <- new.env()
  state$now <- 0
  state$budgets <- numeric()
  testthat::local_mocked_bindings(
    should_skip_internet_check = function() TRUE,
    http_elapsed = function() state$now,
    apply_request_timeout_config = function(req, timeout_config) {
      state$budgets <- c(state$budgets, timeout_config$total_timeout_seconds)
      req
    },
    perform_request = function(req) {
      state$now <- state$now + 3
      stop("Could not resolve host")
    },
    .package = "aisdk"
  )
  for (routes in list("https://one.test", c("https://one.test", "https://two.test"))) {
    state$now <- 0
    state$budgets <- numeric()
    retries <- if (length(routes) == 1) 3L else 0L
    expect_error(suppressMessages(post_to_api(routes, list(), list(x = 1),
      max_retries = retries, total_timeout_seconds = 5, initial_delay_ms = 0)),
      class = "aisdk_api_timeout_error")
    expect_equal(state$budgets, c(5, 2))
  }
})

test_that("rate limits and network backoff cannot extend a short deadline", {
  state <- new.env()
  state$n <- 0L
  testthat::local_mocked_bindings(
    should_skip_internet_check = function() TRUE,
    http_elapsed = function() 0,
    perform_request = function(req) {
      state$n <- state$n + 1L
      httr2::response(status_code = 429L, url = req$url, method = "POST",
                      headers = list("retry-after" = "10"), body = charToRaw("{}"))
    },
    stream_perform_connection = function(req) {
      state$n <- state$n + 1L
      stop("Connection timed out")
    },
    .package = "aisdk"
  )
  withr::local_options(aisdk.retry_jitter = 0)
  for (f in list(post_to_api, post_multipart_to_api, request_json_from_api)) {
    expect_error(suppressMessages(f("https://example.test", list(), body = list(x = "a"),
      total_timeout_seconds = 0.2)), class = "aisdk_api_timeout_error")
  }
  expect_error(suppressMessages(stream_from_api("https://example.test", list(), list(x = "a"),
    function(...) NULL, total_timeout_seconds = 0.2)), class = "aisdk_api_timeout_error")
  expect_identical(state$n, 4L)
})

test_that("API response text cannot be interpreted as a local JSON filename", {
  path <- withr::local_tempfile()
  writeLines('{"secret":true}', path)
  testthat::local_mocked_bindings(
    should_skip_internet_check = function() TRUE,
    perform_request = function(req) httr2::response(status_code = 200L, url = req$url,
      method = "POST", body = charToRaw(path)), .package = "aisdk"
  )
  value <- post_to_api("https://example.test", list(), list(x = 1), max_retries = 0L)
  expect_identical(value[["_raw_response"]], path)
})

test_that("network exceptions advance the same exponential backoff as HTTP errors", {
  state <- new.env()
  state$delays <- numeric()
  testthat::local_mocked_bindings(
    should_skip_internet_check = function() TRUE,
    perform_request = function(req) stop("Could not resolve host"),
    http_retry_wait = function(delay_ms, deadline) {
      state$delays <- c(state$delays, delay_ms)
    },
    .package = "aisdk"
  )
  expect_error(suppressMessages(post_to_api("https://example.test", list(), list(x = "a"),
    max_retries = 3, initial_delay_ms = 100, backoff_factor = 2)), class = "aisdk_api_error")
  expect_equal(state$delays, c(100, 200, 400))
})
