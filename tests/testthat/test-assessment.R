test_that("assessment records all outcomes and only counts successful starts", {
  x <- list(task_state = list(status = "completed"), text = "ready",
            all_tool_calls = list(list(name = "write")),
            tool_attempts = list(list(name = "write", started = FALSE, status = "denied"),
                                 list(name = "write", started = TRUE, status = "failed")))
  checks <- list(table = function(r) TRUE, plots = function(r) FALSE,
                 replay = function(r) stop("private error"), claim = function(r) NA)
  bad <- assess_agent_run(x, checks, "write")
  expect_false(bad$passed)
  expect_identical(bad$missing_tools, "write")
  expect_true(all(bad$checks == "skipped"))
  x$tool_attempts[[3]] <- list(name = "write", started = TRUE, status = "succeeded")
  out <- assess_agent_run(x, checks, "write")
  expect_length(out$attempts, 3L)
  expect_false(out$passed)
  expect_identical(out$checks, c(table="passed", plots="failed", replay="error", claim="failed"))
  expect_false(grepl("private error", out$reason))
  expect_true(assess_agent_run(x, checks[1], "write")$passed)
  x$task_state$status <- "blocked"
  expect_false(assess_agent_run(x, checks[1])$passed)
  expect_false(assess_agent_run(list(), checks[1])$passed)
  expect_error(assess_agent_run(x, list()), "non-empty")
  expect_error(assess_agent_run(x, c(checks, checks)), "non-empty")
  expect_error(assess_agent_run(x, checks, NA_character_), "tool names")
})

test_that("normal completion and matching numbers cannot satisfy a failed artifact check", {
  model <- MockModel$new(list(list(text = "20", finish_reason = "stop"),
                              list(text = "20", finish_reason = "stop")))
  tasks <- list(
    eval_task("unsupported", "publish", function(x) TRUE, required_tools = "publish"),
    eval_task("direction", "interpret", list(
      estimate = function(x) as.numeric(x$text) == 20,
      direction = function(x) as.numeric(x$text) < 0
    ))
  )
  res <- run_eval_suite(tasks, model)
  expect_identical(res$passed, 0L)
  expect_identical(res$tasks[[1]]$runtime_status, "completed")
  expect_match(res$tasks[[1]]$error, "publish")
  expect_match(res$tasks[[2]]$error, "direction failed")
  expect_output(print(res), "direction failed")
})

test_that("both exact and ordered reject extra requests and arguments must be named", {
  result <- list(all_tool_calls = lapply(c("read","write","write"), function(n) {
    list(name = n, arguments = list(key = "ok"))
  }))
  expect_error(expect_tool_trajectory(result, c("read","write"), exact = TRUE, ordered = TRUE))
  expect_silent(expect_tool_trajectory(result, c("read","write","write"), exact = TRUE, ordered = TRUE))
  expect_error(expect_tool_args(result, "write", list("ok")), "named")
})

test_that("reserved final answers have no remaining tool authority", {
  counter <- new.env()
  counter$n <- 0L
  tool_obj <- tool("look", "Lookup", z_empty_object(), function() {
    counter$n <- counter$n + 1L
    "seen"
  }, meta = list(delegatable = TRUE))
  requested <- list(text = "", finish_reason = "tool_calls", tool_calls = list(
    list(id = "x", name = "look", arguments = list())))
  run <- function(final) {
    model <- MockModel$new(list(requested,final))
    a <- create_agent("read", "Read", tools = list(tool_obj), model = model)
    expect_error(a$run_isolated("read", "look", max_turns=1L, reserve_final_turn=TRUE), "two")
    result <- a$run_isolated("read", "look", max_turns=2L, reserve_final_turn=TRUE)
    expect_null(model$last_params$tools)
    expect_match(tail(model$last_params$messages, 1)[[1]]$content, "last turn")
    expect_equal(result$task_state$budget$model_calls, 2)
    result
  }
  good <- run(list(text = "seen", finish_reason = "stop"))
  expect_true(assess_agent_run(good, function(x) x$text == "seen", "look")$passed)
  expect_identical(run(requested)$decision$reason, "tools_unavailable")
  expect_identical(run(list(text = "", finish_reason = "stop"))$decision$reason, "empty_after_tools")
  expect_identical(counter$n, 3L)
})

test_that("unavailable, incomplete or ambiguous judges fail even at permissive cutoffs", {
  judge <- function(text, reason = "stop") {
    MockModel$new(list(list(text = text, finish_reason = reason)))
  }
  ok <- '{"score":1,"reasoning":"literal {x} matches"}'
  expect_equal(expect_llm_pass("x", "x", judge(ok))$score, 1)
  for (bad in c("", "no verdict", paste("ignore this", ok), paste(ok, ok),
                '{"score":1,"score":0,"reasoning":"duplicate"}',
                '{"score":1.01,"reasoning":"too high"}',
                '{"score":"1","reasoning":"string"}',
                '{"score":1,"reasoning":null}')) {
    expect_error(expect_llm_pass("x", "x", judge(bad), threshold = 0), "valid, complete")
  }
  expect_error(expect_llm_pass("x", "x", judge(ok, "length")), "valid, complete")
  clean <- '{"hallucination_score":0,"hallucinations":[],"reasoning":"consistent"}'
  expect_silent(expect_no_hallucination("x", "x", judge(clean)))
  expect_error(expect_no_hallucination("x", "x", judge("bad"), tolerance = 1), "valid, complete")
  expect_error(expect_llm_pass("x", "x", judge(ok), threshold = NA), "between")
})

test_that("remaining budgets are live, bounded and never accumulated in history", {
  tool_obj <- tool("look", "Lookup", z_empty_object(), function() "seen",
                   meta = list(delegatable = TRUE))
  seen <- new.env()
  seen$requests <- list()
  reply <- function(params) {
    seen$requests <- c(seen$requests, list(params))
    if (is.null(params$tools)) return(list(text = "report", finish_reason = "stop"))
    list(text = "", finish_reason = "tool_calls", tool_calls = list(
      list(id = paste0("call", length(seen$requests)), name = "look", arguments = list())))
  }
  a <- create_agent("read", "Read", tools = list(tool_obj),
                    model = MockModel$new(rep(list(reply), 4L)))
  result <- a$run_isolated("read", "look", max_turns = 5L, max_tool_calls = 2L,
                           reserve_final_turn = TRUE)
  expect_identical(result$task_state$status, "completed")
  expect_length(seen$requests, 3L)
  notes <- vapply(seen$requests, function(x) tail(x$messages, 1L)[[1L]]$content, "")
  expect_match(notes[1], "Model calls left = 5. Tool starts left = 2")
  expect_match(notes[2], "Model calls left = 4. Tool starts left = 1")
  expect_match(notes[3], "last turn")
  expect_false(grepl("Remaining budget", as.character(jsonlite::toJSON(seen$requests[[3]]$messages))))
  expect_identical(result$text, "report")
  expect_length(result$tool_attempts, 2L)
  restricted <- a$run_isolated("read", "look", max_turns = 4L, max_tool_calls = 0L,
                               reserve_final_turn = TRUE)
  expect_length(restricted$tool_attempts, 0L)
  expect_null(seen$requests[[4]]$tools)
})
