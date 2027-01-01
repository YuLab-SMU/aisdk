test_that("specific repairs spend only available slack above one complete check", {
  x <- new.env(parent = emptyenv())
  x$max_model_calls <- 8
  x$review <- list(reserve = 1, checkpoint_calls = function() 3L)
  first <- review_work_budget(x, 1L, "No plot")
  expect_match(first, "correction")
  expect_error(review_work_budget(x, 2L, "No plot"))
  second <- review_work_budget(x, 2L, "Wrong scale")
  expect_match(second, "correction")
  expect_error(review_work_budget(x, 3L, "No table"))
  expect_error(review_work_budget(x, 2L, "Wrong scale"))
  expect_equal(review_report_reserve(x), 2)
})

test_that("a restored review can use its last complete pair without tools", {
  run <- function(status) {
    reader <- MockModel$new(list(list(text="verified", finish_reason="stop")))
    worker <- create_agent("write", "Write", model=MockModel$new(list(
      list(text="A result.", finish_reason="stop"))))
    state <- new.env(parent = emptyenv())
    policy <- delivery_review(function(ask) "checked evidence", function(text, ask) {
      ask(reader, list(list(role="user",content="check")), 100L)
      state$v <- verify_prose(text, function(s) c(s1=status, coverage="supported"))
      state$v
    }, function(text) state$v, checkpoint_calls = function() 0L)
    worker$run_isolated("Report", allowed_tools = character(), max_turns = 2L,
                        max_tool_calls = 0L, review = policy)
  }
  a <- run("supported")
  expect_identical(a$text, "A result.")
  expect_true(a$task_state$details$report_recovery)
  expect_length(a$usage_records, 2L)
  b <- run("unsupported")
  expect_identical(b$text, "")
  expect_length(b$usage_records, 2L)
})

test_that("recovery protects a whole multi-reader close across a charged overrun", {
  x <- new.env(parent = emptyenv())
  x$review <- list(reserve = 2, checkpoint_calls = function() 3L)
  x$max_model_calls <- 12L
  x$recover <- TRUE
  x$review_floor <- review_report_reserve(x)
  expect_equal(x$review_floor, 6)
  expect_false(review_rebalance(x, 0L))
  expect_false(review_rebalance(x, 9L))
  expect_true(review_rebalance(x, 6L))
  expect_equal(x$review_floor, 3)
  expect_false(review_rebalance(x, 7L))
  expect_lt(review_time(x, 89, TRUE, TRUE), 89)
  expect_equal(review_time(x, 8, TRUE, TRUE), 4)
  x$recover <- FALSE
  expect_equal(review_time(x, 8, TRUE, TRUE), 8)
})

test_that("the last diagnostic survives a long result preview", {
  log <- paste0("begin ", strrep("x", 10000), " finished")
  p <- result_preview(NULL, log, 180L)
  expect_true(startsWith(p, "begin"))
  expect_true(endsWith(p, "finished"))
  expect_lte(nchar(p), 180)
})
