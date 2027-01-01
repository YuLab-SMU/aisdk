delivery_worker <- function(replies) {
  seen <- new.env(parent = emptyenv())
  seen$writes <- 0L
  seen$requests <- list()
  seen$evidence <- NULL
  action <- tool("save", "Save", z_empty_object(), function() {
    seen$writes <- seen$writes + 1L
    seen$evidence <- "checked snapshot"
    "done"
  }, meta = list(delegatable = TRUE))
  m <- MockModel$new(lapply(replies, function(reply) {
    force(reply)
    function(p) {
      seen$requests <- c(seen$requests, list(p))
      if (is.function(reply)) reply(p) else reply
    }
  }))
  a <- create_agent("report", "Report", model = m, tools = list(action))
  seen$run <- function(...) a$run_isolated("Report", "save", ...)
  seen$read <- function() seen$evidence
  seen
}

delivery_action <- function(id = "save") {
  list(text = "", finish_reason = "tool_calls", tool_calls = list(
    list(id = id, name = "save", arguments = list())))
}
delivery_text <- function(text = "ready") list(text = text, finish_reason = "stop")
delivery_timeout <- function(p) rlang::abort("transport down", class = "aisdk_api_network_error")

test_that("a checked checkpoint freezes actions, including on resumed reports", {
  x <- delivery_worker(list(delivery_action(), delivery_timeout, delivery_text("bad"),
                            delivery_text(), delivery_text()))
  run <- function() x$run(checkpoint = x$read, verify = function(t) identical(t, "ready"),
                          recover = TRUE, max_turns = 5, repair_hint = "Recheck.")
  result <- run()
  expect_identical(result$task_state$status, "completed")
  expect_true(result$task_state$details$request_retried)
  expect_true(result$task_state$details$corrected)
  expect_length(result$usage_records, 4)
  expect_identical(result$usage_records[[2L]]$finish_reason, "error")
  expect_equal(result$task_state$budget$tool_calls_started, 1)
  expect_length(result$task_state$budget$requests, 4)
  expect_false(grepl("checked snapshot", as.character(jsonlite::toJSON(result$messages_added))))
  again <- run()
  expect_equal(again$task_state$budget$tool_calls_started, 0)
  expect_true(again$task_state$details$checkpoint_used)
  expect_equal(x$writes, 1L)
  for (r in x$requests[-1]) {
    expect_length(r$tools, 0)
    expect_length(r$tool_choice, 0)
    s <- vapply(r$messages, function(m) grepl("checked snapshot", m$content), TRUE)
    expect_equal(sum(s), 1L)
  }
  y <- delivery_worker(list(delivery_action()))
  out <- y$run(checkpoint = function() "ready", verify = function(t) TRUE)
  expect_identical(out$decision$reason, "tools_unavailable")
  expect_equal(y$writes, 0)
})

test_that("unavailable or changing checkpoints prevent release", {
  for (bad in list(FALSE, TRUE, NA, " ", c("one", "two"), strrep("x", 8193),
                   function() stop("private_data"))) {
    x <- delivery_worker(list(delivery_text()))
    get <- if (is.function(bad)) bad else function() bad
    r <- x$run(checkpoint = get, verify = function(t) TRUE)
    expect_identical(r$decision$reason, "checkpoint_error")
    expect_length(x$requests, 0)
    expect_false(grepl("private_data", paste(capture.output(str(r$task_state)), collapse = "")))
  }
  x <- delivery_worker(list(delivery_text()))
  expect_error(x$run(checkpoint = x$read), "verify")
  expect_error(x$run(recover = NA), "recover")
  expect_error(x$run(recover = TRUE, direct_tool = "save"), "direct_tool")
  r <- x$run(checkpoint = x$read, verify = function(t) TRUE)
  expect_identical(r$decision$reason, "checkpoint_missing")
  for (stale in list(NULL, "different")) {
    y <- delivery_worker(list(function(p) { y$evidence <- stale; delivery_text() }))
    y$evidence <- "original"
    out <- y$run(checkpoint = y$read, verify = function(t) TRUE)
    expect_identical(out$decision$reason, "checkpoint_changed")
    expect_identical(out$text, "")
    expect_false(out$task_state$can_finalize)
  }
})

test_that("transport recovery is bounded and never reopens side effects", {
  x <- delivery_worker(list(delivery_timeout, delivery_text()))
  expect_identical(x$run(recover = TRUE)$task_state$status, "completed")
  for (replies in list(list(delivery_action(), delivery_timeout, delivery_action()),
                       list(delivery_timeout, delivery_timeout, delivery_text()))) {
    y <- delivery_worker(replies)
    r <- suppressMessages(y$run(recover = TRUE, max_turns = 4))
    expect_identical(r$decision$reason, "network_error")
    expect_length(y$requests, 2)
    expect_lte(y$writes, 1L)
  }
  for (args in list(list(recover = TRUE, max_turns = 1L), list(recover = FALSE))) {
    y <- delivery_worker(list(delivery_timeout, delivery_text()))
    expect_identical(suppressMessages(do.call(y$run, args))$decision$reason, "network_error")
    expect_length(y$requests, 1L)
  }
  y <- delivery_worker(list(function(p) {
    e <- simpleError("connection reset")
    attr(e, "aisdk_no_replay") <- TRUE
    stop(e)
  }, delivery_text()))
  expect_identical(suppressMessages(y$run(recover = TRUE))$decision$reason, "network_error")
  expect_length(y$requests, 1L)
})

test_that("automatic last calls report, with an explicit opt-out", {
  for (reserve in list(NULL, FALSE)) {
    x <- delivery_worker(list(delivery_action(), delivery_text()))
    r <- x$run(max_turns = 5L, max_tool_calls = 1L, reserve_final_turn = reserve)
    expect_identical(r$task_state$status, "completed")
    expect_identical(is.null(x$requests[[2]]$tools), is.null(reserve))
  }
})

test_that("a hook cannot silently replace an accepted report", {
  for (revision in c("bad", "ready too")) {
    x <- delivery_worker(list(delivery_text()))
    out <- x$run(verify = function(t) startsWith(t, "ready"),
                 hooks = create_hooks(on_generation_end = function(x) list(text = revision)))
    ok <- revision != "bad"
    expect_identical(out$task_state$can_finalize, ok)
    expect_identical(out$text, if (ok) revision else "")
    expect_identical(out$run_state, out$task_state)
    expect_length(out$usage_records, 1L)
  }
})

test_that("an empty checked report gets one shorter tool-free attempt", {
  for (second in list(delivery_text(), delivery_text(""))) {
    x <- delivery_worker(list(list(text = "", finish_reason = "length"), second, delivery_text()))
    out <- x$run(checkpoint = function() "checked", verify = function(t) TRUE)
    expect_length(x$requests, 2L)
    expect_length(x$requests[[2L]]$tools, 0)
    expect_identical(out$task_state$status, if (nzchar(second$text)) "completed" else "blocked")
  }
})

test_that("the last default turn cannot mutate a long-running project", {
  for (reserve in list(NULL, FALSE)) {
    source <- tool("read", "Read", z_object(page = z_number()), function(page) {
      paste("page", page)
    }, meta = list(delegatable = TRUE))
    calls <- lapply(1:4, function(i) {
      list(text = "", finish_reason = "tool_calls", tool_calls = list(
        list(id = paste0("read", i), name = "read", arguments = list(page = i))))
    })
    model <- MockModel$new(c(calls, list(delivery_text())))
    a <- create_agent("reader", "Read", model = model, tools = list(source))
    out <- a$run_isolated("read", "read", max_turns = 5L, max_tool_calls = 10L,
                          reserve_final_turn = reserve)
    expect_identical(out$task_state$status, "completed")
    expect_equal(out$task_state$budget$tool_calls_started, 4)
    expect_identical(is.null(model$last_params$tools), is.null(reserve))
  }
})

test_that("failed and late checks cannot fail open", {
  x <- delivery_worker(list(delivery_text()))
  r <- x$run(checkpoint = function() { Sys.sleep(.06); "late" },
             verify = function(t) TRUE, timeout = .02)
  expect_identical(r$decision$reason, "timeout")
  expect_length(x$requests, 0L)
  y <- delivery_worker(list(delivery_text()))
  checked <- y$run(verify = function(t) stop("timeout while checking"), recover = TRUE)
  expect_identical(checked$decision$reason, "verification_error")
  expect_length(y$requests, 1L)
})

test_that("pending diagnostics guide work without approving it or reopening closed tools", {
  x <- delivery_worker(list(delivery_action(), delivery_text()))
  note <- "Please check the visible margins."
  read <- function() if (!x$writes) list(feedback = note) else x$read()
  out <- x$run(checkpoint = read, verify = function(t) TRUE)
  contains <- function(y) grepl(note, as.character(jsonlite::toJSON(y)), fixed = TRUE)
  expect_true(contains(x$requests[[1L]]$messages))
  expect_false(contains(x$requests[[2L]]$messages))
  expect_false(contains(out$messages_added))
  expect_equal(x$writes, 1L)
  expect_length(x$requests[[2L]]$tools, 0L)
  expect_identical(out$task_state$details$checkpoint_feedback, 1L)
  expect_identical(out$task_state$status, "completed")

  y <- delivery_worker(list(delivery_text()))
  y$evidence <- list(feedback = note)
  out <- y$run(checkpoint = y$read, verify = function(t) TRUE)
  expect_identical(out$decision$reason, "checkpoint_missing")
  expect_false(out$task_state$details$checkpoint_used)
  for (invalid in list(list(feedback = ""), list(feedback = NA_character_),
                       list(feedback = strrep("a", 1025)), list(feedback = note, ok = TRUE))) {
    z <- delivery_worker(list(delivery_text()))
    r <- z$run(checkpoint = function() invalid, verify = function(t) TRUE)
    expect_identical(r$decision$reason, "checkpoint_error")
    expect_length(z$requests, 0L)
  }
  a <- delivery_worker(list(function(p) { a$evidence <- list(feedback = note); delivery_text() }))
  a$evidence <- "ready"
  r <- a$run(checkpoint = a$read, verify = function(t) TRUE)
  expect_identical(r$decision$reason, "checkpoint_changed")
  expect_identical(r$text, "")
  expect_length(a$requests, 1L)
})

test_that("compact reports preserve the task and repair only against checked facts", {
  for (compact in c(TRUE, FALSE)) {
    x <- delivery_worker(list(delivery_action(), delivery_text("[size] 3 because of omissions"),
                              delivery_text("[size] 3")))
    valid <- function(t) verify_claims(t, c(size = "3"))
    out <- x$run(checkpoint = x$read, verify = valid, max_turns = 4L,
                 compact_report = compact, repair_hint = "Check all claims.")
    expect_identical(out$text, "[size] 3")
    expect_equal(x$writes, 1)
    expect_identical(out$task_state$details$claim_audit$status, "supported")
    expect_true(out$task_state$details$corrected)
    expect_length(out$usage_records, 3L)
    for (q in x$requests[-1]) {
      expect_length(q$tools, 0)
      roles <- vapply(q$messages, function(m) m$role, "")
      expect_identical("tool" %in% roles, !compact)
      expect_true(any(vapply(q$messages, function(m) identical(m$content, "Report"), TRUE)))
    }
    prompt <- as.character(jsonlite::toJSON(x$requests[[3]]$messages))
    expect_match(prompt, "size.*unsupported")
    expect_false(grepl("because of omissions", prompt))
    expect_true(any(vapply(out$messages_added, function(m) m$role == "tool", TRUE)))
  }
  x <- delivery_worker(list(delivery_text("[size] 3")))
  expect_error(x$run(compact_report = TRUE), "checkpoint")
  out <- x$run(verify = function(t) verify_claims(t, list(size = function(s) stop("private"))),
               repair_hint = "Retry")
  expect_identical(out$decision$reason, "verification_error")
  expect_length(x$requests, 1L)
  expect_identical(out$text, "")
})

test_that("a changed source cannot be released by an unchanged hook reply", {
  x <- delivery_worker(list(delivery_text("[size] 3")))
  x$evidence <- "r1"
  out <- x$run(checkpoint = x$read, verify = function(t) verify_claims(t, c(size = "3")),
               hooks = create_hooks(on_generation_end = function(r) {
                 x$evidence <- "r2"
                 r
               }))
  expect_identical(out$decision$reason, "revision_rejected")
  expect_identical(out$text, "")
})

test_that("a partial claim report never becomes checked output or repair input", {
  truncated <- list(text = "unchecked prefix", finish_reason = "length")
  for (retry in c(TRUE, FALSE)) {
    x <- delivery_worker(list(truncated, if (retry) delivery_text("[x] valid") else truncated))
    out <- x$run(checkpoint = function() "snapshot", compact_report = TRUE,
                 verify = function(t) verify_claims(t, c(x = "valid")), max_turns = 4L)
    expect_length(x$requests, 2L)
    expect_false(grepl("unchecked prefix", as.character(jsonlite::toJSON(x$requests[[2L]]))))
    expect_identical(out$text, if (retry) "[x] valid" else "")
    expect_identical(out$task_state$can_finalize, retry)
    expect_length(out$usage_records, 2L)
  }
})

test_that("trusted rendering closes a ready report without an inference or another tool", {
  validate <- function(t) verify_claims(t, c(total = "3 observations."))
  render <- function(evidence) paste("[total]", evidence)
  x <- delivery_worker(list(delivery_action(), delivery_timeout))
  snapshot <- function() if (x$writes > 0L) "3 observations."
  result <- x$run(max_turns = 2L, checkpoint = snapshot, verify = validate, render_report = render)
  expect_identical(result$text, "[total] 3 observations.")
  expect_identical(result$task_state$status, "completed")
  expect_identical(result$task_state$details$report_source, "host")
  expect_identical(result$task_state$details$claim_audit$status, "supported")
  expect_equal(result$task_state$budget$model_calls, 1L)
  expect_length(result$usage_records, 1L)
  expect_identical(x$writes, 1L)
  expect_length(x$requests, 1L)
  ready <- x$run(max_turns = 1L, checkpoint = snapshot, verify = validate, render_report = render)
  expect_equal(ready$task_state$budget$model_calls, 0L)
  expect_length(ready$usage_records, 0L)
  expect_identical(ready$text, result$text)
  expect_length(x$requests, 1L)
  expect_identical(x$writes, 1L)
})

test_that("host rendering never bypasses claim verification or release checks", {
  validate <- function(t) verify_claims(t, c(rate = "2 units."))
  render <- function(evidence) "[rate] 2 units."
  x <- delivery_worker(list(delivery_timeout))
  x$evidence <- "snapshot"
  expect_error(x$run(render_report = render), "checkpoint")
  expect_error(x$run(checkpoint = x$read, verify = validate, render_report = render,
                     repair_hint = "correct"), "repair_hint")
  for (f in list(function(e) stop("private error"), function(e) NA_character_,
                 function(e) c("two", "entries"), function(e) " ",
                 function(e) "[rate] 2 units. An intervention caused this.")) {
    bad <- x$run(checkpoint = x$read, verify = validate, render_report = f)
    expect_identical(bad$task_state$status, "blocked")
    expect_identical(bad$text, "")
  }
  for (verify in list(function(t) TRUE, function(t) stop("private"), function(t) NULL)) {
    bad <- x$run(checkpoint = x$read, verify = verify, render_report = render)
    expect_identical(bad$decision$reason, "verification_error")
    expect_identical(bad$text, "")
  }
  hook <- create_hooks(on_generation_end = function(r) {
    r$text <- paste(r$text, "Extra.")
    r
  })
  changed <- x$run(checkpoint = x$read, verify = validate, render_report = render, hooks = hook)
  expect_identical(changed$decision$reason, "revision_rejected")
  expect_identical(changed$text, "")
  stale <- x$run(checkpoint = x$read, verify = validate,
                 render_report = function(e) { x$evidence <- "new"; render(e) })
  expect_identical(stale$decision$reason, "checkpoint_changed")
  expect_identical(stale$text, "")
  expect_length(x$requests, 0)
  expect_identical(x$writes, 0L)
})

test_that("tool notes cannot overwrite a compact evidence request or its correction", {
  a <- delivery_action("first")
  a$text <- "Discard this observation."
  b <- delivery_action("second")
  b$text <- "Also remove this note."
  inspect <- function(p) {
    sent <- as.character(jsonlite::toJSON(p$messages, auto_unbox = TRUE))
    expect_false(grepl("Discard this|Also remove", sent))
    expect_match(sent, "checked snapshot")
    expect_null(p$tools)
    delivery_text()
  }
  x <- delivery_worker(list(a, b, delivery_text("wrong"), inspect))
  out <- x$run(checkpoint = function() if (x$writes >= 2L) x$read(),
               compact_report = TRUE, max_turns = 4L, repair_hint = "Correct.",
               verify = function(t) identical(t, "ready"))
  expect_identical(out$text, "ready")
  expect_equal(x$writes, 2L)
})

test_that("a host can explain the artifact contract on the first tool turn only", {
  x <- delivery_worker(list(delivery_action(), delivery_text()))
  check <- function(text) verify_prose(text, function(s) c(s1 = "supported", coverage = "supported"))
  policy <- delivery_review(function(ask) x$read(), function(text, ask) check(text), check,
                            instructions = "Leave room for review.")
  out <- x$run(review = policy)
  expect_identical(out$text, "ready")
  expect_match(as.character(jsonlite::toJSON(x$requests[[1]]$messages)), "Leave room")
  expect_false(grepl("Leave room", as.character(jsonlite::toJSON(x$requests[[2]]$messages))))
  expect_error(delivery_review(identity, identity, identity, instructions = ""), "guidance")
})

test_that("a planned review protects the full correction pair through artifact checks", {
  run <- function(budget, extra = FALSE, estimate = function() 2L) {
    x <- delivery_worker(list(delivery_action(), delivery_text("One. Extra."), delivery_text("One.")))
    reader <- MockModel$new(rep(list(delivery_text("ok")), 5L))
    read <- function(ask) ask(reader, list(list(role = "user", content = "check")), 200)
    confirm <- function(text) if (identical(text, x$approved)) x$verdict else FALSE
    p <- delivery_review(function(ask) {
      if (!x$writes) return(NULL)
      if (is.null(x$checked)) {
        read(ask)
        read(ask)
        if (extra) read(ask)
        x$checked <- TRUE
      }
      x$read()
    }, function(text, ask) {
      read(ask)
      v <- verify_prose(text, function(spans) {
        c(if (length(spans) == 2L) c(s1 = "supported", s2 = "cause") else c(s1 = "supported"),
          coverage = "supported")
      })
      if (isTRUE(v)) {
        x$approved <- text
        x$verdict <- v
      }
      v
    }, confirm, checkpoint_calls = estimate)
    x$result <- x$run(max_turns = budget, review = p)
    x
  }
  ok <- run(7)
  expect_identical(ok$result$text, "One.")
  expect_equal(ok$result$task_state$details$draft_call, 4L)
  expect_equal(ok$result$task_state$details$first_review_call, 5L)
  expect_equal(ok$result$task_state$details$report_reserve, 4L)
  expect_length(ok$result$usage_records, 7L)
  expect_match(paste(unlist(ok$requests[[1]]$messages), collapse = " "), "including this one: 1")
  expect_match(paste(unlist(ok$requests[[3]]$messages), collapse = " "), "Keep these supported.*One[.]")
  rewrite <- paste(unlist(ok$requests[[3]]$messages), collapse = " ")
  expect_match(rewrite, "s2.*cause")
  expect_match(rewrite, "Rebuild the entire answer")
  expect_false(grepl("Extra.", rewrite, fixed = TRUE))
  expect_null(ok$requests[[3]]$tools)
  low <- run(6)
  expect_equal(low$writes, 0L)
  expect_identical(low$result$decision$reason, "checkpoint_budget")
  extra <- run(7, TRUE)
  expect_identical(extra$result$decision$reason, "review_budget")
  expect_length(extra$result$usage_records, 3L)
  expect_identical(extra$result$text, "")
  bad <- run(7, estimate = function() -1L)
  expect_identical(bad$result$decision$reason, "checkpoint_error")
  expect_equal(bad$writes, 0L)
})

test_that("a review outage resumes only its failed request and preserves the correction pair", {
  run <- function(budget = 8L, failure = delivery_timeout, recover = TRUE, estimate = 2L) {
    x <- delivery_worker(list(delivery_action(), delivery_text("Draft."), delivery_text("Done.")))
    reader <- MockModel$new(list(delivery_text(), failure, function(p) {
      expect_null(p$tools)
      expect_identical(p$messages[[1]]$content, "second")
      delivery_text()
    }, delivery_text(), delivery_text()))
    read <- function(ask, prompt) ask(reader, list(list(role = "user", content = prompt)), 250L)
    valid <- function(text) verify_prose(text, function(s) {
      c(s1 = if (text == "Done.") "supported" else "cause", coverage = "supported")
    })
    policy <- delivery_review(function(ask) {
      if (!x$writes) return(NULL)
      if (!is.null(ask)) {
        read(ask, "first")
        read(ask, "second")
      }
      x$read()
    }, function(text, ask) {
      read(ask, "judge")
      valid(text)
    }, valid, checkpoint_calls = function() estimate)
    x$result <- x$run(max_turns = budget, recover = recover, review = policy)
    x
  }
  ok <- run()
  expect_identical(ok$result$text, "Done.")
  expect_equal(ok$writes, 1L)
  expect_length(ok$result$usage_records, 8L)
  details <- ok$result$task_state$details
  expect_equal(details$interrupted_call, 3L)
  expect_equal(details$recovery_call, 4L)
  expect_equal(details$repair_call, 7L)
  expect_equal(details$recheck_call, 8L)
  expect_equal(details$review_calls, 5L)
  expect_true(details$request_retried)
  expect_identical(ok$result$usage_records[[3L]]$finish_reason, "error")
  denied <- function(p) {
    e <- simpleError("Connection reset")
    attr(e, "aisdk_no_replay") <- TRUE
    stop(e)
  }
  for (x in list(run(5L, estimate = 0L), run(failure = denied), run(recover = FALSE))) {
    expect_identical(x$result$decision$reason, "review_transport")
    expect_identical(x$result$text, "")
    expect_null(x$result$task_state$details$recovery_call)
    expect_length(x$result$usage_records, 3L)
    expect_equal(x$writes, 1L)
  }
  rebalanced <- run(7L)
  expect_true(rebalanced$result$task_state$details$report_recovery)
  expect_equal(rebalanced$result$task_state$details$recovery_call, 4L)
  expect_identical(rebalanced$result$decision$reason, "verification_failed")
  expect_length(rebalanced$result$usage_records, 6L)
  expect_identical(run(failure = function(p) stop("bad payload"))$result$decision$reason,
                   "checkpoint_error")
})

test_that("an interrupted judge may retry once but cannot release stale evidence", {
  run <- function(change = FALSE, fail_again = FALSE) {
    x <- delivery_worker(list(delivery_text("Answer.")))
    x$evidence <- "orig"
    reader <- MockModel$new(list(function(p) {
      if (change) x$evidence <- "different"
      delivery_timeout(p)
    }, if (fail_again) delivery_timeout else delivery_text()))
    valid <- function(text) verify_prose(text, function(s) c(s1 = "supported", coverage = "supported"))
    policy <- delivery_review(function(ask) x$read(), function(text, ask) {
      ask(reader, list(list(role = "user", content = "Review.")), 60L)
      valid(text)
    }, valid, checkpoint_calls = function() 0L)
    x$run(review = policy, max_turns = 5L, recover = TRUE)
  }
  ok <- run()
  expect_identical(ok$text, "Answer.")
  expect_equal(ok$task_state$details$recovery_call, 3L)
  changed <- run(TRUE)
  expect_identical(changed$decision$reason, "checkpoint_changed")
  expect_identical(changed$text, "")
  expect_length(changed$usage_records, 2L)
  twice <- run(fail_again = TRUE)
  expect_identical(twice$decision$reason, "review_transport")
  expect_identical(twice$text, "")
  expect_length(twice$usage_records, 3L)
})

test_that("one artifact correction can use the optional rewrite without skipping final review", {
  attempt <- function(budget, pass = TRUE, repaired = TRUE) {
    x <- delivery_worker(list(delivery_action("first"), delivery_action("repair"),
                              delivery_text("Candidate.")))
    reader <- MockModel$new(rep(list(delivery_text("checked")), 5L))
    inspect <- function(ask) ask(reader, list(list(role = "user", content = "check")), 100L)
    policy <- delivery_review(function(ask) {
      if (!x$writes) return(NULL)
      if (!is.null(ask)) {
        inspect(ask)
        inspect(ask)
      }
      if (x$writes == 1L || !repaired) return(list(feedback = "Correct the artifact."))
      x$read()
    }, function(text, ask) {
      inspect(ask)
      x$verdict <- verify_prose(text, function(s) {
        c(s1 = if (pass) "supported" else "value", coverage = "supported")
      })
      x$verdict
    }, function(text) x$verdict, checkpoint_calls = function() 2L)
    x$out <- x$run(max_turns = budget, review = policy)
    x
  }
  short <- attempt(7L)
  expect_identical(short$out$decision$reason, "checkpoint_budget")
  expect_equal(short$writes, 1L)
  x <- attempt(8L)
  expect_identical(x$out$text, "Candidate.")
  expect_equal(x$writes, 2L)
  expect_length(x$out$usage_records, 8L)
  expect_null(x$requests[[3]]$tools)
  expect_equal(x$out$task_state$details$report_reserve, 2L)
  expect_equal(x$out$task_state$details$first_review_call, 8L)
  rejected <- attempt(8L, pass = FALSE)
  expect_identical(rejected$out$text, "")
  expect_length(rejected$out$usage_records, 8L)
  expect_false(rejected$out$task_state$can_finalize)
  broken <- attempt(8L, repaired = FALSE)
  expect_identical(broken$out$text, "")
  expect_equal(broken$writes, 2L)
  expect_false(broken$out$task_state$can_finalize)
})

test_that("a final citation check may use the spare rewrite but never exceed the cap", {
  attempt <- function(budget, bad = FALSE) {
    x <- delivery_worker(list(delivery_action(), delivery_text("Candidate.")))
    reader <- MockModel$new(rep(list(delivery_text("checked")), 3L))
    policy <- delivery_review(function(ask) x$read(), function(text, ask) {
      for (i in 1:2) ask(reader, list(list(role = "user", content = "check")), 100)
      x$v <- verify_prose(text, function(s) c(s1 = if (bad) "value" else "supported",
                                             coverage = "supported"))
      x$v
    }, function(text) x$v, checkpoint_calls = function() 0L)
    x$out <- x$run(max_turns = budget, review = policy)
    x
  }
  # A planned draft normally has a second pair. The first review
  # can need two calls (e.g. an incomplete evidence link).
  good <- attempt(5L)
  expect_identical(good$out$text, "Candidate.")
  expect_length(good$out$usage_records, 4L)
  expect_true(good$out$task_state$details$review_extension)
  expect_false(good$out$task_state$details$corrected)
  bad <- attempt(5L, TRUE)
  expect_identical(bad$out$text, "")
  expect_length(bad$out$usage_records, 4L)
  expect_false(bad$out$task_state$can_finalize)
})
