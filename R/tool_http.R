# Only the transport overlaps. R callbacks (including approval, request
# construction, decoding, hooks and history updates) stay on the main thread.
tool_get_request <- function(spec, timeout = NULL) {
  if (is.character(spec)) spec <- list(url = spec)
  if (!is.list(spec) || !is.character(spec$url) || length(spec$url) != 1L ||
      is.na(spec$url) || !grepl("^https?://", spec$url, ignore.case = TRUE) ||
      grepl("[[:cntrl:]]", spec$url) ||
      any(!names(spec) %in% c("url", "headers"))) {
    rlang::abort("A GET tool must build an HTTP(S) URL or a list with url and optional headers.")
  }
  headers <- spec$headers
  if (!is.null(headers) && length(headers) > 0L) {
    hdr_list <- as.list(headers)
    hdr_names <- names(hdr_list)
    valid_names <- !is.null(hdr_names) && all(nzchar(trimws(hdr_names))) &&
      !any(grepl("[[:cntrl:]]", hdr_names))
    valid_vals <- all(vapply(hdr_list, function(v) {
      is.character(v) && length(v) == 1L && !is.na(v) && !grepl("[[:cntrl:]]", v)
    }, logical(1)))
    if (!valid_names || !valid_vals) {
      rlang::abort("GET headers must be a named character vector or list of scalar strings without control characters.")
    }
    headers <- hdr_list
  }
  timeout <- timeout %||% 30
  if (!is.numeric(timeout) || length(timeout) != 1L || !is.finite(timeout) || timeout <= 0) {
    rlang::abort("A GET timeout must be a positive number of seconds.")
  }
  # Avoid waiting for the first response to negotiate HTTP/2 on a shared host.
  handle <- curl::new_handle(timeout_ms = ceiling(timeout * 1000), followlocation = FALSE,
                             pipewait = FALSE)
  if (length(headers)) curl::handle_setheaders(handle, .list = headers)
  list(url = spec$url, handle = handle, timeout = timeout)
}

# Never use the shared default pool or resume unfinished requests later.
close_tool_pool <- function(pool) {
  for (handle in curl::multi_list(pool)) curl::multi_cancel(handle)
}

submit_tool_get <- function(request, pool, state) {
  slot <- new.env(parent = emptyenv())
  session_deadline <- state$limits$deadline %||% Inf
  deadline <- min(session_deadline, proc.time()[["elapsed"]] + request$timeout)
  curl::curl_fetch_multi(request$url, handle = request$handle, pool = pool,
    done = function(response) slot$response <- response,
    fail = function(message) {
      slot$error <- message
      slot$failed_at <- proc.time()[["elapsed"]]
    })
  function() {
    while (is.null(slot$response) && is.null(slot$error)) {
      if (!is.null(state$interrupted)) stop(state$interrupted)
      now <- proc.time()[["elapsed"]]
      remaining <- deadline - now
      if (remaining <= 0) {
        if (now >= session_deadline) state$stop_reason <- "timeout"
        rlang::abort("GET deadline exceeded.", class = "aisdk_tool_timeout")
      }
      res <- curl::multi_run(timeout = remaining, poll = TRUE, pool = pool)
      if (is.null(slot$response) && is.null(slot$error) && identical(res$pending, 0L)) {
        rlang::abort("GET request did not complete.")
      }
    }
    if (!is.null(slot$error)) {
      failed_at <- slot$failed_at %||% proc.time()[["elapsed"]]
      is_timeout <- grepl("timed? out|timeout", slot$error, ignore.case = TRUE) ||
        failed_at >= session_deadline
      if (is_timeout) {
        if (failed_at >= session_deadline) state$stop_reason <- "timeout"
        rlang::abort("GET deadline exceeded.", class = "aisdk_tool_timeout")
      }
      rlang::abort(slot$error)
    }
    response <- slot$response
    if (response$status_code < 200L || response$status_code >= 300L) {
      rlang::abort(sprintf("GET returned HTTP %d.", response$status_code))
    }
    text <- rawToChar(response$content)
    Encoding(text) <- "UTF-8"
    text
  }
}

# The factory binds the same builder for direct Tool$run and for dispatch.
# Wrappers (e.g. cache_tool) keep their own executor and are never bypassed.
bind_tool_get <- function(builder, meta) {
  force(builder)
  force(meta)
  function(args) {
    args$.envir <- NULL
    tool_get_request(builder(args), meta[["timeout_seconds"]])
  }
}

run_tool_get <- function(build, args) {
  pool <- curl::new_pool()
  on.exit(close_tool_pool(pool), add = TRUE)
  submit_tool_get(build(args), pool, new_tool_dispatch())()
}

tool_concurrency <- function() {
  n <- getOption("aisdk.tool_concurrency", 1L)
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 2) return(1L)
  as.integer(min(n, 16L))
}

tool_host_concurrency <- function() {
  n <- getOption("aisdk.tool_host_concurrency", 6L)
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1) return(6L)
  as.integer(min(floor(n), 16L))
}

# Stop at the first barrier. No grouping by name, reordering, or assumptions
# about arbitrary R closures, shared handles, computer tools or repaired calls.
adjacent_get_count <- function(calls, start, tools, width) {
  resources <- character()
  for (i in seq.int(start, min(length(calls), start + width - 1L))) {
    name <- calls[[i]]$name
    if (!is.character(name) || length(name) != 1L || is.na(name)) break
    obj <- find_tool(tools, name)
    if (is.null(attr(obj, "aisdk_get", exact = TRUE)) || !identical(obj$layer, "llm")) break
    meta <- obj$meta
    key <- meta[["resource_id"]]
    if (!isTRUE(meta[["read_only"]]) || !isTRUE(meta[["concurrency_safe"]]) ||
        !isTRUE(meta[["idempotent"]]) ||
        !is.character(key) || length(key) != 1L || is.na(key) ||
        !nzchar(trimws(key)) || key %in% resources) break
    resources <- c(resources, key)
  }
  max(1L, length(resources))
}
