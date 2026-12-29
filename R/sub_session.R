#' @keywords internal
format_child_context_handles <- function(resolved) {
  if (length(resolved) == 0) {
    return("")
  }
  lines <- c("[SELECTED CONTEXT HANDLES]")
  for (handle in resolved) {
    lines <- c(
      lines,
      sprintf("- %s (%s): %s", handle$id %||% "", handle$kind %||% "", handle$title %||% ""),
      if (nzchar(handle$summary %||% "")) paste0("  ", handle$summary) else NULL,
      if (nzchar(handle$accessor %||% "")) paste0("  accessor: ", handle$accessor) else NULL
    )
  }
  paste(lines, collapse = "\n")
}

#' @keywords internal
compact_child_trace <- function(child) {
  history <- child$get_history()
  if (length(history) == 0) {
    return(list())
  }
  lapply(seq_along(history), function(i) {
    msg <- history[[i]]
    list(
      index = i,
      role = msg$role %||% "unknown",
      preview = trim_context_preview(as.character(msg$content %||% ""), max_chars = 220L)
    )
  })
}

#' @keywords internal
record_sub_session_result <- function(parent, result) {
  state <- parent$get_context_state()
  state$sub_sessions <- c(state$sub_sessions %||% list(), list(result))
  if (isTRUE(result$success)) state$active_facts <- merge_state_items(
    state$active_facts,
    list(list(
      text = sprintf("Sub-session `%s` completed: %s", result$id %||% "child", trim_context_preview(result$summary %||% "", max_chars = 180L)),
      source = "sub_session",
      timestamp = result$completed_at %||% as.character(Sys.time())
    )),
    max_items = 8L
  )
  state$tool_digest <- c(
    state$tool_digest %||% list(),
    list(list(
      tool = "sub_session_query",
      status = if (isTRUE(result$success)) "ok" else "error",
      summary = result$summary %||% "",
      timestamp = result$completed_at %||% as.character(Sys.time())
    ))
  )
  state <- append_context_event(
    state,
    "sub_session_completed",
    list(
      id = result$id %||% "",
      success = as.character(isTRUE(result$success)),
      turns = as.character(result$turns %||% 0L)
    )
  )
  parent$set_context_state(state)
  invisible(parent)
}

#' Run a Bounded Child Session
#'
#' Creates a child with separate history, memory and R bindings. Its context
#' tools can read explicitly selected parent handles. Parent tool approvals
#' still apply. Set a tool's `meta$delegatable` to FALSE to exclude it.
#' Computer tools, R execution, skill scripts and agent delegation require
#' explicit opt-in via `meta$delegatable = TRUE`.
#' External effects of arbitrary user functions cannot be isolated by an R
#' environment. Recursive sub-session delegation is disabled.
#'
#' @param session Parent `ChatSession` or `SharedSession`.
#' @param task Focused child task.
#' @param context_handles Optional context handle IDs to summarize for the child.
#' @param max_turns Hard cap on main model turns. Zero prevents model calls.
#' @param budget Optional metadata. Named list entries `max_model_calls` and
#'   `max_tool_calls` additionally bound model calls and tool starts.
#' @param timeout Optional seconds available for the child. Checked between
#'   operations and passed to model transports. Running R tools are cooperative.
#' @return A compact result including `success`, `status`, `reason` and
#'   `turns` (main model calls, excluding individual messages). `usage`,
#'   `usage_coverage` and `cost_usd` summarize billable work. Parent totals
#'   already include this work when the child ran inside a tool.
#' @export
sub_session_query <- function(session,
                              task,
                              context_handles = NULL,
                              max_turns = 3L,
                              budget = NULL,
                              timeout = NULL) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("`session` must be a ChatSession or SharedSession.")
  }
  session$sub_session_query(task, context_handles, max_turns, budget, timeout)
}

# Shared execution limits for child sessions and standalone delegated agents.
# Neither inherits project memory, R bindings or history implicitly.
BoundedChatSession <- R6::R6Class(
  "BoundedChatSession",
  inherit = ChatSession,
  public = list(
    limits = NULL,
    initialize = function(limits, ...) {
      super$initialize(..., envir = new.env(parent = baseenv()))
      self$limits <- list2env(limits, parent = emptyenv())
      self$set_context_management_mode("off")
    }
  )
)

# Build session-bound tools only after constructing the child. Passing the
# parent's closures unchanged would retain their original memory and tools.
ChildChatSession <- R6::R6Class(
  "ChildChatSession",
  inherit = BoundedChatSession,
  public = list(
    initialize = function(parent, shared, limits, ...) {
      super$initialize(limits, ...)
      configured <- parent$get_model_options()
      self$set_model_options(context_window = configured$context_window,
                             max_output_tokens = configured$max_output_tokens)
      bound <- c(context_query_tool_names(), "memory_write")
      tools <- parent$get_tools()
      excluded <- vapply(Filter(function(t) isFALSE(t$meta$delegatable), tools),
                         function(t) t$name, character(1))
      delegated <- Filter(function(t) {
        if (t$name %in% bound) return(FALSE)
        safe_default <- !identical(t$layer, "computer") &&
          !t$name %in% c("r_eval", "r_session_state", "execute_r_code",
                         "execute_r_code_local", "execute_skill_script",
                         "write_file", "edit_file", "bash", "bash_execute") &&
          t$name != "delegate_task" && !startsWith(t$name, "delegate_to_")
        isTRUE(t$meta$delegatable %||% safe_default)
      }, tools)
      available <- c(delegated, context_tools_for(self, parent, shared))
      private$.tools <- Filter(function(t) !t$name %in% excluded, available)
    }
  )
)

child_limit <- function(value, default = Inf) {
  if (is.null(value)) return(default)
  if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0) {
    rlang::abort("Child limits must be non-negative numbers.")
  }
  value
}

run_child_session <- function(session, task, context_handles = NULL, max_turns = 3L,
                              budget = NULL, timeout = NULL, hooks = NULL) {
  task <- as.character(task %||% "")
  if (length(task) != 1L || is.na(task) || !nzchar(trimws(task))) {
    rlang::abort("`task` must be a non-empty string.")
  }
  max_turns <- as.integer(min(.Machine$integer.max, child_limit(max_turns, default = 3L)))

  options <- if (is.list(budget)) budget else list()
  limits <- list(
    max_turns = max_turns,
    max_model_calls = floor(child_limit(options[["max_model_calls"]])),
    max_tool_calls = floor(child_limit(options[["max_tool_calls"]])),
    tool_starts = 0L,
    deadline = proc.time()[["elapsed"]] + child_limit(timeout)
  )
  ids <- unique(as.character(unlist(context_handles, use.names = FALSE)))
  shared <- if (length(ids)) {
    Filter(function(h) h$id %in% ids, list_context_handles(session, persist = FALSE))
  } else {
    list()
  }
  context_block <- format_child_context_handles(shared)
  child_system <- paste(
    c(
      "You are a bounded child session. Answer the focused task with compact findings only.",
      "You may read parent context through provided handles. Writes stay in the child R scope.",
      if (nzchar(context_block)) context_block else NULL
    ),
    collapse = "\n\n"
  )

  child <- ChildChatSession$new(
    parent = session, shared = shared, limits = limits,
    model = tryCatch(session$get_model(), error = function(e) session$get_model_id()),
    registry = session$get_metadata("registry", default = NULL),
    hooks = hooks, system_prompt = child_system, max_steps = max_turns
  )

  started_at <- as.character(Sys.time())
  response <- tryCatch(
    child$send(task),
    error = function(e) {
      partial <- attach_call_accounting(
        list(text = paste0("Sub-session error: ", conditionMessage(e))),
        attr(e, "usage_records") %||% list()
      )
      structure(partial, class = "sub_session_error")
    }
  )
  status <- response$task_state$status %||% "error"
  success <- identical(status, "completed")
  summary <- trim_context_preview(response$text %||% "", max_chars = 600L)
  result <- list(
    id = context_handle_id("sub_session", digest::digest(paste(task, started_at))),
    task = trim_context_preview(task, max_chars = 240L),
    success = success,
    summary = summary,
    context_handles = as.character(context_handles %||% character(0)),
    turns = response$steps %||% child$limits$turns %||% 0L,
    status = status,
    run_id = response$task_state$run_id,
    usage = response$usage,
    cost_usd = response$cost_usd,
    usage_coverage = response$usage_coverage,
    reason = response$decision$reason %||% status,
    max_turns = max_turns,
    budget = budget,
    timeout = timeout,
    started_at = started_at,
    completed_at = as.character(Sys.time()),
    trace = compact_child_trace(child)
  )
  record_sub_session_result(session, result)
  result
}
