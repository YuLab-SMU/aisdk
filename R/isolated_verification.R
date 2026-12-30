# A checkpoint belongs to the host. Do not copy its contents or raw
# exceptions into history, run traces, or a retry prompt after failure.
isolated_block <- function(reason) {
  rlang::abort("Isolated delivery check stopped the run.",
               class = "aisdk_child_limit", reason = reason)
}

isolated_checkpoint <- function(limits, prior) {
  value <- tryCatch({
    if (is.null(limits$review)) limits$checkpoint() else
      limits$checkpoint(if (is.null(prior)) limits$ask else NULL)
  }, error = function(e) {
    if (inherits(e, "aisdk_child_limit")) stop(e)
    isolated_block("checkpoint_error")
  })
  if (proc.time()[["elapsed"]] >= limits$deadline) isolated_block("timeout")
  if (is.list(value) && !is.object(value) && identical(names(value), "feedback")) {
    note <- value[[1L]]
    if (!is.character(note) || length(note) != 1L || is.na(note) ||
        nchar(note) > 1024L || !nzchar(trimws(note))) isolated_block("checkpoint_error")
    if (!is.null(prior)) isolated_block("checkpoint_changed")
    return(list(feedback = note))
  }
  if (!is.null(value) && (!is.character(value) || length(value) != 1L || is.na(value) ||
                          nchar(value) > 8192L || !nzchar(trimws(value)))) {
    isolated_block("checkpoint_error")
  }
  if (!is.null(prior) && !identical(prior, value)) isolated_block("checkpoint_changed")
  value
}

isolated_verify <- function(limits, text, evidence) {
  if (proc.time()[["elapsed"]] >= limits$deadline) return(NULL)
  limits$claim_audit <- NULL
  verdict <- tryCatch({
    if (is.null(limits$review)) {
      limits$verify(text)
    } else if (isTRUE(limits$review_active)) {
      limits$verify(text, limits$ask)
    } else {
      limits$review$confirm(text)
    }
  }, error = function(e) {
    if (inherits(e, "aisdk_child_limit")) stop(e)
    NULL
  })
  if (!is.null(evidence)) isolated_checkpoint(limits, evidence)
  if (!is.null(limits$review)) {
    if (!review_valid(verdict)) return(NULL)
    if (isTRUE(verdict) && isTRUE(limits$review_active)) {
      confirmed <- tryCatch(limits$review$confirm(text), error = function(e) NULL)
      if (!identical(verdict, confirmed)) return(NULL)
    }
  }
  if (inherits(verdict, "aisdk_claim_verdict")) {
    limits$claim_audit <- attr(verdict, "claim_audit", exact = TRUE)
    if (is.function(limits$render_report)) {
      audit <- limits$claim_audit
      if (!is.data.frame(audit) || !nrow(audit) || length(audit$status) != nrow(audit) ||
          (isTRUE(verdict) && !isTRUE(all(audit$status == "supported")))) return(NULL)
    }
    return(isTRUE(verdict))
  }
  if (is.function(limits$render_report)) return(NULL)
  verdict
}

isolated_render_report <- function(limits, evidence) {
  text <- tryCatch(limits$render_report(evidence), error = function(e) NULL)
  if (proc.time()[["elapsed"]] >= limits$deadline) isolated_block("timeout")
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      !nzchar(trimws(text)) || nchar(text) > 32768L) isolated_block("report_error")
  text
}
