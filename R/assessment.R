# Named, host-owned gates. Never turn a model's assertion that a check ran into
# evidence, or allow an empty set of checks to approve a deliverable.
assessment_checks <- function(check) {
  if (is.function(check)) check <- list(check = check)
  if (!is.list(check) || !length(check) || is.null(names(check)) ||
      anyNA(names(check)) || any(!nzchar(trimws(names(check)))) ||
      anyDuplicated(names(check)) || !all(vapply(check, is.function, logical(1)))) {
    rlang::abort("`check` must be a function or a non-empty named list of check functions.")
  }
  check
}

assessment_tools <- function(names) {
  if (!is.character(names) || anyNA(names) || any(!nzchar(trimws(names))) ||
      anyDuplicated(names)) {
    rlang::abort("`required_tools` must contain unique, non-empty tool names.")
  }
  names
}

#' Check a completed agent run against independent evidence
#'
#' Distinguish the runtime stopping normally from the output satisfying a
#' particular contract. Checks run locally, with no further model calls by
#' the evaluator. All requested checks must return a single logical TRUE.
#' Inspect the underlying artifacts in checks rather than trusting the model's
#' description. Use trusted, read-only functions. Do not execute generated
#' code in the host process. Passing covers only the supplied checks.
#'
#' @param result Result of [generate_text()] or an agent run.
#' @param check A function of the result, or a named list of such functions.
#'   Each should return TRUE on success. A thrown error records a check error
#'   without including the exception text. Remaining checks still run.
#' @param required_tools Names of tools that must have at least one successful
#'   start and return in this run's own attempt ledger. A request alone, a
#'   refusal, or a failed execution cannot satisfy this requirement.
#' @return A list containing `passed`, `runtime_status`, per-check outcomes,
#'   `missing_tools`, a ledger of tool attempt names and statuses, and a reason.
#'   Checks are skipped for an incomplete run or an unmet tool requirement.
#' @examples
#' answer <- list(task_state = list(status = "completed"), text = "unconfirmed")
#' assess_agent_run(answer, list(measured = function(x) identical(x$text, "measured")))
#' @export
assess_agent_run <- function(result, check, required_tools = character()) {
  check <- assessment_checks(check)
  required_tools <- assessment_tools(required_tools)
  state <- result$task_state %||% result$run_state
  status <- state$status %||% "unknown"
  ledger <- lapply(result$tool_attempts, function(x) {
    list(name = x$name, status = x$status, started = isTRUE(x$started))
  })
  success <- Filter(function(x) x$started && identical(x$status, "succeeded"), ledger)
  missing <- setdiff(required_tools, vapply(success, function(x) x$name, ""))
  outcomes <- stats::setNames(rep("skipped", length(check)), names(check))
  reason <- NA_character_
  if (!identical(status, "completed")) {
    reason <- result$decision$reason %||% status
  } else if (length(missing)) {
    reason <- paste("Missing successful tools", paste(missing, collapse = ", "))
  } else {
    outcomes <- vapply(check, function(f) {
      tryCatch(if (isTRUE(f(result))) "passed" else "failed", error = function(e) "error")
    }, "")
    bad <- outcomes != "passed"
    if (any(bad)) reason <- paste(paste(names(outcomes)[bad], outcomes[bad]), collapse = ", ")
  }
  list(passed = all(outcomes == "passed"), runtime_status = status,
       checks = outcomes, missing_tools = missing, attempts = ledger, reason = reason)
}
