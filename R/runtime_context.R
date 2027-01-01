# Result values live outside the transcript and serialized metadata. A handle
# is immutable. A fresh store or a different branch cannot resolve the ID.
result_store <- function(session = NULL) {
  if (is.null(session)) return(new.env(parent = emptyenv()))
  # Sessions may share their execution environment. Keep raw values on
  # the owning R6 object, separate from that environment and its bindings.
  private <- session$.__enclos_env__$private
  if (is.null(private$.results)) private$.results <- new.env(parent = emptyenv())
  private$.results
}

available_result_handles <- function(session) {
  store <- result_store(session)
  branch <- session$get_metadata("console_branch_id", "main")
  now <- as.numeric(Sys.time())
  store$entries <- Filter(function(x) x$handle$expires_at > now, store$entries %||% list())
  items <- Filter(function(x) identical(x$handle$branch, branch), store$entries)
  unname(lapply(items, function(x) x$handle))
}

result_lm_summary <- function(value) {
  paste(class(value)[1L], deparse1(stats::formula(value)), "n =", stats::nobs(value),
        "coefficients", safe_to_json(utils::head(stats::coef(value))))
}

result_preview <- function(value, text, width) {
  if (is.data.frame(value)) {
    cols <- utils::head(names(value), 8L)
    types <- vapply(cols, function(n) {
      x <- value[[n]]
      sprintf("%s <%s> NA=%d", n, class(x)[1L], sum(is.na(x)))
    }, "")
    text <- paste(sprintf("%d rows x %d columns", nrow(value), ncol(value)),
                  paste(types, collapse = ", "),
                  safe_to_json(utils::head(value[cols], 2L)), sep = "\n")
  } else if (inherits(value, "lm")) {
    text <- result_lm_summary(value)
  } else {
    pos <- regexpr("error|failed|exception", text, ignore.case = TRUE)
    if (nchar(text) > width) {
      # A handle preserves the complete result, but even its first
      # preview should include exit diagnostics at the end of a long log.
      if (pos > width) text <- substring(text, max(1, pos - 40))
      if (nchar(text) > width) return(bounded_result_preview(text, width))
    }
  }
  trim_context_preview(text, width)
}

store_tool_result <- function(scope, tool_result, text, width) {
  if (is.null(scope$store)) scope$store <- result_store(scope$session)
  store <- scope$store
  id <- runtime_id("result:")
  value <- tool_result$raw_result
  preview <- tryCatch(result_preview(value, text, width), error = function(e) {
    trim_context_preview(text, width)
  })
  handle <- compact_context_handle(id, "tool_result", tool_result$name, preview,
                                   accessor = "context_get", location = "local",
                                   ref = list(type = "tool_result"))
  handle$version <- 1L
  handle$branch <- scope$branch
  handle$chars <- nchar(text)
  handle$expires_at <- as.numeric(Sys.time()) + 3600
  store$entries[[id]] <- list(handle = handle, value = value, text = text)
  store$entries <- utils::tail(store$entries, 32L)
  handle
}

result_page <- function(store, branch, id, detail = "summary", offset = 0, limit = NULL,
                        columns = NULL) {
  item <- store$entries[[id]]
  h <- item$handle
  if (is.null(h) || !identical(h$branch, branch) || h$expires_at <= as.numeric(Sys.time())) {
    rlang::abort("Result handle expired or not found on this branch.")
  }
  if (!identical(detail, "full")) return(h)
  offset <- as.integer(offset %||% 0)
  limit <- as.integer(limit %||% if (is.data.frame(item$value)) 10L else 1200L)
  if (length(offset) != 1L || is.na(offset) || offset < 0 ||
      length(limit) != 1L || is.na(limit) || limit < 1) rlang::abort("Invalid result slice.")
  if (is.data.frame(item$value)) {
    cols <- unlist(columns, use.names = FALSE) %||% utils::head(names(item$value), 12L)
    if (length(cols) > 20 || !all(cols %in% names(item$value))) rlang::abort("Invalid result columns.")
    total <- nrow(item$value)
    n <- min(50L, limit, max(0, total - offset))
    content <- item$value[offset + seq_len(n), as.character(cols), drop = FALSE]
    while (n > 1 && nchar(safe_to_json(content)) > 4096L) {
      n <- n %/% 2L
      content <- utils::head(content, n)
    }
    if (nchar(safe_to_json(content)) > 4096L) rlang::abort("Row too large. Select fewer columns.")
  } else {
    total <- nchar(item$text)
    n <- min(4096L, limit, max(0, total - offset))
    content <- if (n) substr(item$text, offset + 1L, offset + n) else ""
  }
  list(handle = h, content = content, next_offset = if (offset + n < total) offset + n)
}

# A worker without a reader cannot redeem handles. Keep the end of a log
# (exit diagnostics, test summary) as well as its beginning. The marker
# counts against the same character allowance as the content.
bounded_result_preview <- function(text, width) {
  marker <- sprintf("\n[Partial result, %d chars. Middle omitted.]\n", nchar(text))
  keep <- width - nchar(marker)
  head <- floor(keep / 2)
  paste0(substr(text, 1L, head), marker,
         substr(text, nchar(text) - (keep - head) + 1L, nchar(text)))
}

# Only the copy sent to a model is shortened. Keep all_tool_results intact
# even for tools returning data frames and other R objects.
budget_tool_results <- function(scope, results, tools = NULL) {
  n <- max(1L, length(results))
  # Only child sessions bind a reader to this worker's result store.
  # An arbitrary delegated tool named context_get does not have that access.
  inline <- inherits(scope$session, "BoundedChatSession") &&
    (isTRUE(scope$limits$strict_tools) || is.null(find_tool(tools, "context_get")))
  default_width <- min(if (inline) 8192 else 4096, max(128, floor(scope$window / (2 * n))))
  for (i in seq_along(results)) {
    tr <- results[[i]]
    cap <- find_tool(tools, tr$name)$meta[["max_result_chars"]]
    width <- if (is.numeric(cap) && length(cap) == 1L && is.finite(cap) && cap >= 128) {
      min(default_width, floor(cap))
    } else default_width
    text <- paste(tr$result, collapse = "\n")
    if (nchar(text) <= width || (!inline && identical(tr$name, "context_get"))) next
    if (inline) {
      shown <- bounded_result_preview(text, width)
    } else {
      h <- store_tool_result(scope, tr, text, min(800L, width))
      shown <- paste0("[Partial result, ", h$chars, " chars. context_get handle_id=", h$id,
                      ", detail=full]\n", h$summary)
      if (nchar(shown) > width) shown <- trim_context_preview(shown, width)
      results[[i]]$handle_id <- h$id
    }
    scope$saved_tokens <- scope$saved_tokens + max(0, context_tokens(text) - context_tokens(shown))
    results[[i]]$model_result <- shown
  }
  results
}

result_reader <- function(session = NULL, store = NULL, branch = "main", parent = NULL,
                          shared_ids = character()) {
  force(store)
  force(branch)
  tool(
    name = "context_get",
    description = "Read a context handle. Page a result by character or table row, starting at offset 0.",
    parameters = z_object(
      handle_id = z_string("Context handle ID"),
      detail = z_enum(c("summary", "full"), description = "Detail level", default = "summary"),
      offset = z_integer("Zero-based offset", nullable = TRUE),
      limit = z_integer("Up to 4096 characters or 50 rows", nullable = TRUE),
      columns = z_array(z_string("Column name"), nullable = TRUE),
      .required = c("handle_id")
    ),
    execute = function(args) {
      id <- args$handle_id
      if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
        rlang::abort("`handle_id` must be a non-empty string.")
      }
      if (startsWith(id, "result:")) {
        owner <- if (!is.null(parent) && id %in% shared_ids) parent else session
        return(result_page(if (!is.null(owner)) result_store(owner) else store,
                           if (!is.null(owner)) owner$get_metadata("console_branch_id", "main") else branch,
                           id, args$detail %||% "summary", args$offset, args$limit, args$columns))
      }
      if (is.null(session)) rlang::abort("Unknown run result handle.")
      source <- session
      if (!is.null(parent) && id %in% shared_ids && is.null(find_context_handle(session, id))) {
        source <- parent
      }
      context_get(source, id, args$detail %||% "summary")
    }
  )
}

runtime_window <- function(model, session, params) {
  provider <- model$provider %||% ""
  id <- model$model_id %||% ""
  options <- if (!is.null(session)) session$get_model_options()
  info <- tryCatch(resolve_known_model_info(provider, id), error = function(e) NULL)
  window <- params[["context_window"]] %||% options$context_window %||%
    model$capabilities$context_window %||% info$context$context_window %||%
    infer_session_context_window(provider, id)
  if (length(window) == 1 && is.finite(window) && window > 0) window else Inf
}

request_schema_tokens <- function(params, model) {
  tools <- lapply(params$tools, function(t) {
    if (inherits(t, "Tool")) t$to_api_format(model$provider %||% "openai") else t
  })
  format <- params$response_format
  if (inherits(format, "z_schema")) format <- schema_to_list(format)
  ceiling(context_tokens(tools) + context_tokens(format) + context_tokens(params$tool_choice))
}

# Work on the transport copy only. The local transcript, stable system prompt,
# current user request, and all tool exchanges since that request stay intact.
fit_request_history <- function(messages, limit, initial_len, prefix, assembled_system) {
  if (estimate_prompt_tokens(messages) <= limit) return(messages)
  # Drop complete old conversational turns, never one side of a tool pair.
  user <- which(vapply(messages, function(m) {
    identical(m$role, "user") && !is_tool_result_message(m)
  }, logical(1)))
  user <- user[user <= initial_len]
  if (length(user)) {
    fixed <- vapply(messages, function(m) m$role %in% c("system", "developer"), logical(1))
    keep <- fixed | seq_along(messages) >= max(user)
    costs <- vapply(messages, function(m) estimate_prompt_tokens(list(m)), numeric(1))
    remaining <- limit - sum(costs[keep])
    for (start in rev(utils::head(user, -1L))) {
      group <- seq.int(start, min(which(keep & !fixed)) - 1L)
      need <- sum(costs[group[!fixed[group]]])
      if (need > remaining) break
      remaining <- remaining - need
      keep[group] <- TRUE
    }
    messages <- messages[keep]
  }
  # Reduce only the generated context suffix. Never abbreviate user-supplied
  # system instructions or a tool schema to fit a request.
  if (is.character(assembled_system) && length(assembled_system) == 1L &&
      estimate_prompt_tokens(messages) > limit && length(messages) &&
      identical(messages[[1]]$role, "system") && is.character(messages[[1]]$content)) {
    system <- messages[[1]]$content
    marker <- "[COMPACTED CONVERSATION CONTEXT]"
    heading <- paste(c(prefix, marker), collapse = "\n\n")
    if (startsWith(assembled_system, heading) && startsWith(system, assembled_system)) {
      # Sandbox and tool instructions are appended after the session context.
      suffix <- substring(system, nchar(assembled_system) + 1L)
      messages[[1]]$content <- paste0(heading, suffix)
    }
  }
  messages
}

# Keep recent, complete visible observations only. A truncated argument,
# provider reasoning or a long draft must never become an assistant note.
remember_tool_note <- function(scope, index, text) {
  if (!is.character(text) || length(text) != 1L || is.na(text) ||
      nchar(text) > 1024L || !nzchar(trimws(text)) ||
      grepl("</?(think|thinking|reasoning)([[:space:]>]|$)", text, ignore.case = TRUE)) {
    return(invisible(NULL))
  }
  scope$tool_notes[[as.character(index)]] <- text
  scope$tool_notes <- utils::tail(scope$tool_notes, 4L)
  invisible(NULL)
}

prepare_model_request <- function(scope, model, params, purpose, initial_len) {
  # Explicitly delegated work consumes the same child allowance.
  ancestor <- scope$parent
  while (!is.null(ancestor)) {
    limits <- ancestor$limits
    if (!is.null(limits)) {
      if (length(ancestor$records) >= limits$max_model_calls) {
        rlang::abort("Child model-call allowance exhausted.", class = "aisdk_child_limit",
                     reason = "max_model_calls")
      }
      remaining <- limits$deadline - proc.time()[["elapsed"]]
      if (remaining <= 0) rlang::abort("Child deadline exhausted.", class = "aisdk_child_limit",
                                      reason = "timeout")
      if (is.finite(remaining)) {
        params$timeout_seconds <- min(params$timeout_seconds %||% Inf, remaining)
        params$total_timeout_seconds <- min(params$total_timeout_seconds %||% Inf, remaining)
      }
    }
    ancestor <- ancestor$parent
  }
  window <- scope$window
  params$context_window <- NULL
  output <- params$max_output_tokens %||% params$max_tokens %||%
    scope$output %||% min(4096, ceiling(window * 0.2))
  margin <- min(1024, ceiling(window * 0.05))
  limit <- max(0, window - output - margin)
  calibration <- get_token_calibration_factor(scope$session, generation_model_id(model))
  fixed <- request_schema_tokens(params, model)
  messages <- params$messages
  notes <- if (purpose == "main") scope$tool_notes
  for (key in names(notes)) {
    i <- as.integer(key)
    # Notes belong to the original assistant tool turns. A compact report
    # or a replacement request can have a different shape at the same index.
    if (i > length(messages) || !identical(messages[[i]]$role, "assistant")) next
    messages[[i]]$content <- notes[[key]]
  }
  raw_before <- fixed + estimate_prompt_tokens(messages)
  before <- ceiling(raw_before * calibration)
  saved <- if (purpose == "main") scope$saved_tokens else 0
  if (purpose == "main") scope$saved_tokens <- 0
  if (before > limit && purpose != "policy") {
    # Optional observations must never crowd out the task or tool evidence.
    if (length(notes)) messages <- params$messages
    has_summary <- !is.null(scope$session) && purpose %in% c("main", "finalizer") &&
      scope$session$get_context_management_mode() != "off" &&
      scope$session$get_context_state()$compacted_message_count > 0
    raw_msg_limit <- max(0, floor(limit / calibration) - fixed)
    messages <- fit_request_history(messages, raw_msg_limit, initial_len,
                                    params$system_cache_prefix, if (has_summary) scope$assembled_system)
  }
  raw_estimate <- fixed + estimate_prompt_tokens(messages)
  estimate <- ceiling(raw_estimate * calibration)
  delta <- estimate
  reset <- FALSE
  previous <- responses_cursor_size(model)
  if (!is.null(previous)) {
    last <- max(c(0L, which(vapply(messages, function(m) identical(m$role, "assistant"), TRUE))))
    new <- seq_along(messages) > last | vapply(messages, function(m) identical(m$role, "system"), TRUE)
    delta <- ceiling((fixed + estimate_prompt_tokens(messages[new])) * calibration)
    # Never silently discard an implicit direct caller's only copy of a
    # conversation. A ChatSession can resend its own bounded transcript.
    if (estimate <= limit && !is.null(scope$session) &&
        (!identical(messages, params$messages) || previous + delta > limit)) {
      model$reset()
      delta <- estimate
      reset <- TRUE
    } else {
      estimate <- max(estimate, previous + delta)
    }
  }
  check <- list(purpose = purpose, context_window = window, output_reserve = output,
                margin = margin, input_limit = limit, schema_tokens = fixed,
                calibration_factor = calibration,
                raw_estimated_tokens = raw_estimate,
                before_tokens = ceiling(before + saved), estimated_tokens = estimate,
                added_tokens = delta, cursor_reset = reset, sent = estimate <= limit)
  scope$requests[[length(scope$requests) + 1L]] <- check
  if (!check$sent) {
    rlang::abort(sprintf("Estimated input %d exceeds the available %d tokens.", estimate, limit),
                 class = "aisdk_context_limit")
  }
  params$messages <- messages
  params
}
