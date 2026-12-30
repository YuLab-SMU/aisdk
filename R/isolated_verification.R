# A checkpoint belongs to the host. Do not copy its contents or raw
# exceptions into history, run traces, or a retry prompt after failure.
isolated_block <- function(reason) {
  rlang::abort("Isolated delivery check stopped the run.",
               class = "aisdk_child_limit", reason = reason)
}

isolated_checkpoint <- function(limits, prior) {
  value <- tryCatch(limits$checkpoint(), error = function(e) isolated_block("checkpoint_error"))
  if (proc.time()[["elapsed"]] >= limits$deadline) isolated_block("timeout")
  if (!is.null(value) && (!is.character(value) || length(value) != 1L || is.na(value) ||
                          nchar(value) > 8192L || !nzchar(trimws(value)))) {
    isolated_block("checkpoint_error")
  }
  if (!is.null(prior) && !identical(prior, value)) isolated_block("checkpoint_changed")
  value
}

isolated_verify <- function(limits, text, evidence) {
  if (proc.time()[["elapsed"]] >= limits$deadline) return(NULL)
  verdict <- tryCatch(limits$verify(text), error = function(e) NULL)
  if (!is.null(evidence)) isolated_checkpoint(limits, evidence)
  verdict
}
