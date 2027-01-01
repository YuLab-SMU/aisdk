#' Verify every statement against a host evidence rule
#'
#' A report has one line per assertion, in the form `[id] statement`.
#' Keys name local rules, not model-supplied evidence. Every nonblank line
#' needs a unique known key. Unknown keys, extra prose, repeated assertions
#' and missing required claims fail the report. Empty reports never pass.
#'
#' @param text A single report, up to 32768 characters and 128 nonblank lines.
#' @param checks Named character vector or list. Each value is an exact
#'   supported statement or a trusted, read-only function of the entire
#'   statement returning TRUE or FALSE. Bind the source revision and check
#'   all parts, including the subject, units, comparisons and qualifications.
#'   Matching a few numbers or a citation alone does not establish support.
#'   Do not evaluate model code or expose secrets in rule names.
#' @param required Which keys must be present. Defaults to all rules.
#' @return A logical scalar with a `claim_audit` attribute giving the line,
#'   known rule ID and outcome for each check. No raw statement or evidence
#'   is stored in the audit. Use `isTRUE()` to test acceptance. Invalid host
#'   configuration and checker errors raise errors. An isolated worker blocks
#'   on those errors. A literal rejection can use its bounded correction.
#' @details Use as the return value of a worker's `verify` or a mission's
#'   `validate` callback. This interface checks a controlled report against
#'   supplied evidence. It does not infer the entailment of arbitrary prose.
#' @examples
#' observed <- c(4L, 6L, 8L)
#' rules <- list(
#'   count = sprintf("Observed %d rows.", length(observed)),
#'   scope = "The comparison is descriptive."
#' )
#' v <- verify_claims("[count] Observed 3 rows.\n[scope] The comparison is descriptive.", rules)
#' isTRUE(v)
#' attr(v, "claim_audit")
#' @export
verify_claims <- function(text, checks, required = names(checks)) {
  keys <- names(checks)
  plain <- function(x) is.character(x) && length(x) == 1L && !is.na(x) &&
    nzchar(trimws(x)) && !grepl("[[:cntrl:]]", x)
  if ((!is.list(checks) && !is.character(checks)) || !length(checks) ||
      length(checks) > 128L || is.null(keys) || anyNA(keys) || anyDuplicated(keys) ||
      any(!grepl("^[a-zA-Z0-9_-]{1,64}$", keys)) ||
      !all(vapply(checks, function(x) is.function(x) || plain(x), TRUE)) ||
      !is.character(required) || anyDuplicated(required) || !all(required %in% keys)) {
    rlang::abort("Use unique rule IDs, supported statements or functions, and known required IDs.")
  }
  verdict <- function(line, id, status) {
    audit <- data.frame(line = line, id = id, status = status, stringsAsFactors = FALSE)
    structure(all(status == "supported"), claim_audit = audit, class = "aisdk_claim_verdict")
  }
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      nchar(text) > 32768L || !nzchar(trimws(text))) return(verdict(0L, "", "invalid"))
  lines <- trimws(strsplit(text, "\n", fixed = TRUE)[[1L]])
  indices <- which(nzchar(lines))
  if (!length(indices) || length(indices) > 128L) return(verdict(0L, "", "invalid"))
  parts <- regmatches(lines[indices], regexec(
    "^\\[([a-zA-Z0-9_-]{1,64})\\] +(.+)$", lines[indices]
  ))
  ids <- vapply(parts, function(x) if (length(x)) x[2L] else "", "")
  repeats <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  status <- vapply(seq_along(parts), function(i) {
    id <- ids[i]
    if (!nzchar(id) || !plain(parts[[i]][3L])) return("format")
    if (!id %in% keys) return("unknown")
    if (repeats[i]) return("duplicate")
    rule <- checks[[id]]
    statement <- parts[[i]][3L]
    ok <- if (is.function(rule)) rule(statement) else identical(unname(rule), statement)
    if (!isTRUE(ok) && !isFALSE(ok)) rlang::abort("A claim rule must return TRUE or FALSE.")
    if (isTRUE(ok)) "supported" else "unsupported"
  }, "")
  missing <- setdiff(required, ids)
  ids[!ids %in% keys] <- ""
  verdict(c(indices, rep.int(0L, length(missing))), c(ids, missing),
          c(status, rep.int("missing", length(missing))))
}

claim_actionable <- function(audit) {
  bad <- audit$status != "supported"
  state <- audit[["decision"]]
  if (is.character(state) && length(state) == nrow(audit)) {
    active <- bad & !state %in% "deferred"
    if (any(active)) return(active)
  }
  bad
}

claim_feedback <- function(audit) {
  if (is.null(audit)) return("")
  bad <- audit[claim_actionable(audit), , drop = FALSE]
  if (!nrow(bad)) return("")
  tags <- ifelse(nzchar(bad$id), paste0("[", bad$id, "]"), paste("line", bad$line))
  paste("Recheck", paste(utils::head(paste(tags, bad$status), 6L), collapse = ", "),
        "Return the entire corrected report.")
}
