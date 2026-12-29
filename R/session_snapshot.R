# Keep user-visible messages, but discard transient retrieval data, live R
# bindings and model clients. A plain save only includes opted-in memory.
portable_session_snapshot <- function(data, memory, branches, include_memory, hooks, bindings) {
  notes <- new.env(parent = emptyenv())
  note <- function(path, reason) {
    notes$items <- c(notes$items, paste(path, reason))
  }
  if (length(data$tool_names)) note("tools", "rebind when loading")
  if (hooks) note("hooks", "rebind when loading")
  if (length(bindings)) note("workspace", "live objects must be recreated")
  if (length(memory) && !isTRUE(include_memory)) note("memory", "excluded unless explicitly selected")

  clean <- function(value, path) {
    if (is.null(value)) return(NULL)
    if (is.environment(value) || is.function(value) || isS4(value) ||
        inherits(value, c("connection", "formula", "R6")) ||
        typeof(value) %in% c("externalptr", "weakref", "language", "promise", "symbol")) {
      note(path, "live object, rebind manually")
      return(NULL)
    }
    if (is.list(value)) {
      nms <- names(value)
      items <- vector("list", length(value))
      keep <- rep(TRUE, length(value))
      for (i in seq_along(value)) {
        key <- if (is.null(nms)) as.character(i) else nms[[i]]
        field <- paste0(path, ".", key)
        if (grepl("api[._-]?key|password|credential|secret|authorization|(^|[._-])(token|access_token|auth_token|headers)$",
                  key, ignore.case = TRUE)) {
          note(field, "credential field omitted")
          keep[i] <- FALSE
        } else {
          item <- clean(value[[i]], field)
          if (is.null(item) && !is.null(value[[i]])) keep[i] <- FALSE
          items[i] <- list(item)
        }
      }
      names(items) <- nms
      if (is.data.frame(value) && all(keep)) {
        return(structure(items, class = "data.frame", row.names = attr(value, "row.names")))
      }
      return(items[keep])
    }
    if (!is.atomic(value)) {
      note(path, "unsupported object")
      return(NULL)
    }
    # Custom attributes may carry a client or an environment of their own.
    attrs <- attributes(value)
    attributes(value) <- attrs[intersect(names(attrs), c("names", "dim", "dimnames", "class", "levels", "tzone"))]
    value
  }
  selected <- function(values) {
    if (isTRUE(include_memory)) return(values)
    if (is.character(include_memory)) return(values[intersect(names(values), include_memory)])
    NULL
  }
  context <- function(state) {
    if (is.null(state)) return(NULL)
    # Only transcript-derived state can be resumed independently of the R workspace.
    state[intersect(names(state), c("rolling_summary", "compacted_message_count",
                                    "transcript_segments", "last_compaction_at", "version"))]
  }

  data$snapshot_version <- 2L
  data$memory <- selected(memory)
  data$task_state <- diagnostic_payload(data$task_state)
  data$metadata$task_state <- diagnostic_payload(data$metadata$task_state)
  data$metadata$last_run_state <- diagnostic_payload(data$metadata$last_run_state)
  data$metadata$context_state <- context(data$metadata$context_state)
  data$branches <- lapply(branches, function(branch) {
    branch$memory <- selected(branch$memory)
    branch$context <- context(branch$context)
    branch$task_state <- diagnostic_payload(branch$task_state)
    branch
  })
  data <- clean(data, "session")
  data$restore_notes <- unique(notes$items)
  data
}
