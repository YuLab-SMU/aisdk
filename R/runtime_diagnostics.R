diagnostic_content_enabled <- function() {
  isTRUE(getOption("aisdk.diagnostics.include_content", FALSE))
}

# Diagnostics are separate from model input, approval prompts and explicit
# transcript entries. Length-limited previews can still contain credentials.
diagnostic_size <- function(value) {
  if (is.character(value)) {
    return(sprintf("<text: %d chars>", sum(nchar(value), na.rm = TRUE)))
  }
  sprintf("<%s: %d items>", typeof(value), length(value))
}

diagnostic_payload <- function(x) {
  if (diagnostic_content_enabled() || is.null(x)) return(x)
  content <- c("arguments", "args", "prompt", "text", "content", "result", "raw_result",
               "model_result", "message", "goal", "observer_error", "error", "blocker",
               "reasoning", "next_instruction", "needs_user_question", "final_answer_hint",
               "failure_summary", "open_questions", "artifacts", "summary", "input", "output")
  visit <- function(value, key = "") {
    if (is.null(value)) return(NULL)
    if (key %in% content || is.environment(value) || is.function(value)) {
      return(diagnostic_size(value))
    }
    if (is.list(value)) {
      nms <- names(value)
      return(stats::setNames(lapply(seq_along(value), function(i) {
        visit(value[[i]], if (is.null(nms)) "" else nms[[i]])
      }), nms))
    }
    value
  }
  visit(x)
}
