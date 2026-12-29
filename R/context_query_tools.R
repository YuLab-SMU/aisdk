#' Search Session Context
#'
#' Search compact handles for live objects, memory entries, transcript segments,
#' retrieval hits, and artifacts.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param query Search query.
#' @param kinds Optional character vector of handle kinds to include.
#' @param limit Maximum number of handles to return.
#' @return A list of matching context handles.
#' @export
context_search <- function(session, query, kinds = NULL, limit = 5L) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("`session` must be a ChatSession or SharedSession.")
  }
  query <- as.character(query %||% "")
  limit <- max(1L, as.integer(limit %||% 5L))
  handles <- list_context_handles(session)
  search_context_handles(session, handles, query, kinds, limit)
}

search_context_handles <- function(session, handles, query, kinds, limit) {
  if (length(handles) == 0) {
    return(list())
  }

  if (!is.null(kinds) && length(kinds) > 0) {
    kinds <- as.character(kinds)
    handles <- Filter(function(handle) (handle$kind %||% "") %in% kinds, handles)
  }
  if (length(handles) == 0) {
    return(list())
  }

  normalized_query <- normalize_retrieval_query(query)
  if (!nzchar(normalized_query)) {
    return(utils::head(handles, limit))
  }

  scored <- lapply(handles, function(handle) {
    haystack <- paste(handle$id %||% "", handle$kind %||% "", handle$title %||% "", handle$summary %||% "", handle$location %||% "", collapse = " ")
    scored_candidate <- score_retrieval_candidate(
      list(provider = handle$kind %||% "context", title = handle$title %||% "", summary = handle$summary %||% "", preview = handle$location %||% ""),
      normalized_query,
      get_context_management_config_impl(session)
    )
    handle$score <- scored_candidate$score %||% 0
    handle$matched <- retrieval_text_matches(haystack, normalized_query, min_hits = 1L)
    handle
  })
  scored <- Filter(function(handle) isTRUE(handle$matched) || (handle$score %||% 0) > 0, scored)
  if (length(scored) == 0) {
    return(list())
  }
  scores <- vapply(scored, function(handle) as.numeric(handle$score %||% 0), numeric(1))
  scored <- scored[order(scores, decreasing = TRUE)]
  utils::head(scored, limit)
}

#' Get Session Context by Handle
#'
#' Resolve a compact context handle to either its summary metadata or a bounded
#' detailed representation. A `result:` handle has a lifetime of at most
#' one hour and is scoped to its session and branch. Up to 32 large results
#' are retained in memory. File saves omit these temporary values.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param handle_id Context handle ID.
#' @param detail One of `"summary"` or `"full"`.
#' @return A list with handle metadata and optional bounded content.
#' @export
context_get <- function(session, handle_id, detail = c("summary", "full")) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("`session` must be a ChatSession or SharedSession.")
  }
  detail <- match.arg(detail)
  if (!is.character(handle_id) || length(handle_id) != 1L || is.na(handle_id) || !nzchar(handle_id)) {
    rlang::abort("`handle_id` must be a non-empty string.")
  }
  if (startsWith(handle_id, "result:")) {
    return(result_page(result_store(session), session$get_metadata("console_branch_id", "main"),
                       handle_id, detail))
  }
  found <- find_context_handle(session, handle_id)
  if (is.null(found)) {
    rlang::abort(sprintf("Context handle `%s` was not found.", handle_id))
  }
  handle <- found$handle
  if (identical(detail, "summary")) {
    return(handle)
  }

  ref <- handle$ref %||% list()
  type <- ref$type %||% handle$kind %||% ""
  state <- normalize_context_state(found$state)
  content <- switch(type,
    object = inspect_r_object(ref$name %||% handle$title, session = session, detail = "full"),
    memory = render_context_handle_value(session$get_memory(ref$key), detail = "full"),
    transcript = {
      segment <- (state$transcript_segments %||% list())[[as.integer(ref$index %||% 0L)]]
      if (identical(detail, "full")) {
        segment$detail %||% segment$summary %||% ""
      } else {
        segment$summary %||% ""
      }
    },
    retrieval = {
      hit <- (state$retrieval_cache$ranked_hits %||% list())[[as.integer(ref$index %||% 0L)]]
      paste(c(hit$title %||% "", hit$summary %||% "", hit$preview %||% ""), collapse = "\n")
    },
    artifact = {
      path <- ref$path %||% handle$location %||% ""
      if (nzchar(path) && file.exists(path) && !dir.exists(path)) {
        paste(utils::head(readLines(path, warn = FALSE), 200L), collapse = "\n")
      } else {
        handle$summary %||% ""
      }
    },
    handle$summary %||% ""
  )
  list(handle = handle, content = render_context_handle_value(content, detail = "full"))
}

#' Peek at a Live R Object
#'
#' Inspect a live object through the existing semantic inspection adapters.
#'
#' @param session A `ChatSession` or `SharedSession`.
#' @param name Object name in the session environment.
#' @param detail One of `"summary"`, `"structure"`, `"sample"`, or `"full"`.
#' @return A compact inspection string.
#' @export
object_peek <- function(session, name, detail = c("summary", "structure", "sample", "full")) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("`session` must be a ChatSession or SharedSession.")
  }
  detail <- match.arg(detail)
  switch(detail,
    summary = inspect_r_object(name, session = session, detail = "summary"),
    structure = {
      structured <- inspect_r_object(name, session = session, detail = "structured")
      render_context_handle_value(structured, detail = "full", max_chars = 2500L)
    },
    sample = inspect_r_object(name, session = session, detail = "full", head_rows = 6L),
    full = inspect_r_object(name, session = session, detail = "full")
  )
}

#' @keywords internal
normalize_context_tool_kinds <- function(kinds) {
  if (is.null(kinds) || length(kinds) == 0) {
    return(NULL)
  }
  if (is.character(kinds) && length(kinds) == 1L && grepl(",", kinds, fixed = TRUE)) {
    kinds <- strsplit(kinds, ",", fixed = TRUE)[[1]]
  }
  kinds <- trimws(as.character(kinds))
  kinds[nzchar(kinds)]
}

#' Create Context Query Tools
#'
#' Create ordinary `Tool` objects for searching handles, resolving handles,
#' peeking live R objects, and launching bounded child sessions. The
#' `context_get` tool accepts a zero-based `offset`, `limit` and optional
#' `columns` for large tool results. Each page is bounded to 4096 characters
#' or up to 50 table rows. Use the returned `next_offset` to continue.
#'
#' @param session Optional `ChatSession` or `SharedSession` captured by the tools.
#' @return A list of `Tool` objects.
#' @export
create_context_query_tools <- function(session = NULL) {
  context_tools_for(session)
}

# A child owns its scratchpad. Only specifically selected parent handles
# participate in searches or reads; they never grant a parent write target.
context_tools_for <- function(session, parent = NULL, shared = list()) {
  shared_ids <- vapply(shared, function(h) h$id, character(1))
  tools <- list(
    tool(
      name = "context_search",
      description = paste(
        "Search compact handles for live objects, memory, transcript segments, retrieval hits, and artifacts.",
        "Use this before requesting detailed context."
      ),
      parameters = z_object(
        query = z_string("Search query"),
        kinds = z_array(z_string("Handle kind such as object, memory, transcript, retrieval, or artifact"), nullable = TRUE),
        limit = z_integer("Maximum number of handles to return", nullable = TRUE),
        .required = c("query")
      ),
      execute = function(args) {
        handles <- deduplicate_context_handles(c(list_context_handles(session), shared))
        search_context_handles(
          session, handles, as.character(args$query %||% ""),
          normalize_context_tool_kinds(args$kinds %||% NULL),
          max(1L, as.integer(args$limit %||% 5L))
        )
      }
    ),
    result_reader(session, parent = parent, shared_ids = shared_ids),
    tool(
      name = "memory_write",
      description = paste(
        "Save a note to persistent session memory under a key, to recall later via",
        "context_search / context_get. Use it as a scratchpad for facts, decisions,",
        "or progress you want to keep across many tool calls without holding them in",
        "the context window. Writing to an existing key overwrites it."
      ),
      parameters = z_object(
        key = z_string("Short identifier for the note (e.g. 'db_schema', 'todo')"),
        value = z_string("The note content to persist"),
        .required = c("key", "value")
      ),
      execute = function(args) {
        if (is.null(session)) {
          return("Error: memory_write requires a session; none is attached.")
        }
        key <- trimws(args$key %||% "")
        if (!nzchar(key)) {
          return("Error: `key` must be a non-empty string.")
        }
        session$set_memory(key, args$value %||% "")
        sprintf("Saved note to memory under key '%s' (%d chars). Recall it later via context_search/context_get.",
                key, nchar(args$value %||% ""))
      }
    ),
    tool(
      name = "object_peek",
      description = paste(
        "Peek at a live R object through semantic inspection adapters.",
        "Prefer summary or structure before full."
      ),
      parameters = z_object(
        name = z_string("Object name in the session environment"),
        detail = z_enum(c("summary", "structure", "sample", "full"), description = "Inspection detail", default = "summary"),
        .required = c("name")
      ),
      execute = function(args) {
        source <- session
        if (!is.null(parent)) {
          # Do not let the general inspector fall back to the global workspace.
          name <- args$name
          if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name) || startsWith(name, ".")) {
            rlang::abort("Invalid child object name.")
          }
          if (!exists(name, envir = session$get_envir(), inherits = FALSE)) {
            allowed <- any(vapply(shared, function(h) {
              identical(h$kind, "object") && identical(h$ref$name, name)
            }, logical(1)))
            if (!allowed || !exists(name, envir = parent$get_envir(), inherits = FALSE)) {
              rlang::abort("Object is outside the selected child context.")
            }
            source <- parent
          }
        }
        object_peek(
          session = source,
          name = args$name,
          detail = args$detail %||% "summary"
        )
      }
    ),
    tool(
      name = "sub_session_query",
      description = paste(
        "Run a bounded child session for a focused subtask.",
        "Pass only the context handle IDs needed for the subtask."
      ),
      parameters = z_object(
        task = z_string("Focused task for the child session"),
        context_handles = z_array(z_string("Context handle IDs to summarize for the child"), nullable = TRUE),
        max_turns = z_integer("Maximum number of child model turns", nullable = TRUE),
        budget = z_any("Optional budget metadata, including max_model_calls and max_tool_calls", nullable = TRUE),
        timeout = z_integer("Optional timeout in seconds", nullable = TRUE),
        .required = c("task")
      ),
      execute = function(args) {
        sub_session_query(
          session = session,
          task = args$task,
          context_handles = args$context_handles %||% NULL,
          max_turns = args$max_turns %||% 3L,
          budget = args$budget %||% NULL,
          timeout = args$timeout %||% NULL
        )
      }
    )
  )
  if (is.null(parent)) tools else Filter(function(t) t$name != "sub_session_query", tools)
}

#' @keywords internal
context_query_tool_names <- function() {
  c("context_search", "context_get", "object_peek", "sub_session_query")
}

#' @keywords internal
append_unique_tools <- function(tools, extra_tools) {
  tools <- tools %||% list()
  extra_tools <- extra_tools %||% list()
  existing <- vapply(tools, function(tool_obj) tool_obj$name %||% "", character(1))
  for (tool_obj in extra_tools) {
    if (!((tool_obj$name %||% "") %in% existing)) {
      tools <- c(tools, list(tool_obj))
      existing <- c(existing, tool_obj$name %||% "")
    }
  }
  tools
}
