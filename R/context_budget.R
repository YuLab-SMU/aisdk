#' @title Adaptive Context Budget Helpers
#' @description
#' Internal helpers for estimating prompt occupancy, classifying context budget
#' regimes, storing compact session-side context state, and assembling a
#' budget-aware prompt view from raw session history.
#' @name context_budget
NULL

#' @keywords internal
normalize_context_management_mode <- function(mode = NULL) {
  mode <- tolower(trimws(mode %||% getOption("aisdk.context_management", "off")))
  if (!nzchar(mode)) {
    mode <- "off"
  }

  allowed <- c("off", "basic", "adaptive")
  if (!(mode %in% allowed)) {
    rlang::abort(
      sprintf(
        "Context management mode must be one of: %s.",
        paste(allowed, collapse = ", ")
      )
    )
  }

  mode
}

#' @keywords internal
get_session_context_management_mode <- function(session = NULL) {
  mode <- NULL
  if (!is.null(session) && inherits(session, "ChatSession")) {
    mode <- session$get_metadata("context_management_mode", default = NULL)
  }
  normalize_context_management_mode(mode)
}

#' @keywords internal
context_llm_synthesis_enabled <- function(session = NULL) {
  value <- if (!is.null(session) && inherits(session, "ChatSession")) {
    session$get_metadata("context_llm_synthesis", default = NULL)
  } else {
    NULL
  }
  value <- value %||% getOption("aisdk.context_llm_synthesis", FALSE)
  isTRUE(value)
}

#' @keywords internal
resolve_context_synthesis_model <- function(session = NULL) {
  if (!is.null(session) && inherits(session, "ChatSession")) {
    return(session$get_metadata("context_synthesis_model", default = session$get_model_id()))
  }
  NULL
}

#' @keywords internal
resolve_context_synthesis_policy <- function(session = NULL) {
  if (!is.null(session) && inherits(session, "ChatSession")) {
    config <- get_context_management_config_impl(session)
    return(config$llm_synthesis_policy %||% normalize_llm_synthesis_policy())
  }
  normalize_llm_synthesis_policy()
}

#' @keywords internal
context_regime_rank <- function(regime) {
  order <- c(green = 1L, yellow = 2L, orange = 3L, red = 4L, unknown = 0L)
  order[[regime %||% "unknown"]] %||% 0L
}

#' @keywords internal
context_text_char_count <- function(x) {
  if (is.null(x)) {
    return(0)
  }

  if (is.character(x)) {
    vals <- x[!is.na(x)]
    if (length(vals) == 0) {
      return(0)
    }
    return(sum(nchar(vals, type = "chars")))
  }

  if (is.list(x)) {
    rendered <- tryCatch(
      content_blocks_to_text(x),
      error = function(e) tryCatch(
        safe_to_json(x, auto_unbox = TRUE),
        error = function(e2) paste(capture.output(str(x, max.level = 1)), collapse = "\n")
      )
    )
    return(context_text_char_count(rendered))
  }

  context_text_char_count(as.character(x))
}

#' Plain-Text Rendering of Message Content
#'
#' Extracts a plain-text representation from message content that may be a
#' character vector, a content-block list (text/image blocks), or an
#' arbitrary JSON-serializable structure. Part of the package-author
#' extension API.
#'
#' @param content Message content in any supported form.
#' @return A single string (possibly empty).
#' @keywords internal
#' @export
context_message_content_text <- function(content) {
  if (is.null(content)) {
    return("")
  }

  if (is.character(content)) {
    values <- content[!is.na(content)]
    return(paste(values, collapse = "\n"))
  }

  blocks <- tryCatch(
    normalize_content_blocks(content),
    error = function(e) NULL
  )
  if (!is.null(blocks)) {
    pieces <- vapply(blocks, function(block) {
      if (identical(block$type, "input_text")) {
        return(block$text %||% "")
      }
      if (identical(block$type, "input_image")) {
        return(paste0("[image: ", block$value %||% "", "]"))
      }
      ""
    }, character(1))
    return(paste(pieces[nzchar(pieces)], collapse = "\n"))
  }

  rendered <- tryCatch(
    safe_to_json(content, auto_unbox = TRUE),
    error = function(e) paste(capture.output(str(content, max.level = 1)), collapse = "\n")
  )
  as.character(rendered %||% "")
}

#' @keywords internal
estimate_prompt_tokens <- function(messages = list(), system = NULL) {
  # Count serialized block content (including tool_use and media) and the
  # separate tool-call fields used by OpenAI-compatible message formats.
  tokens <- if (nzchar(system %||% "")) 12 + context_tokens(system) else 0
  for (msg in messages %||% list()) {
    if (!is.list(msg)) next
    tokens <- tokens + 8 + context_tokens(msg$content)
    if (is.list(msg$content)) {
      # A remote image URL can be short while its visual input is expensive.
      media <- vapply(msg$content, function(block) {
        is.list(block) && (block$type %||% "") %in% c("input_image", "image_url", "image", "input_file")
      }, logical(1))
      tokens <- tokens + 1024 * sum(media)
    }
    extra <- msg[setdiff(names(msg), c("role", "content"))]
    if (length(extra)) tokens <- tokens + context_tokens(extra)
  }
  ceiling(tokens)
}

# Precomputed per-byte token weights for structure-aware rough estimation.
# Plain ASCII letters/spaces stay at 0.25 tokens/byte (~4 chars/token);
# digits (~0.42), ASCII code/JSON punctuation & newlines (~0.50, matching
# ~2 chars/token on dense JSON/code), and UTF-8 multibyte bytes (~0.34,
# ~1.02 tokens per 3-byte CJK character) prevent the ~12-15% underestimation
# observed on mixed CJK + code/JSON workloads.
.aisdk_byte_token_weights <- local({
  w <- rep(0.50, 256L)
  # Plain ASCII space + letters -> 0.25 tokens/byte
  w[32L + 1L] <- 0.25
  w[(65L:90L) + 1L] <- 0.25
  w[(97L:122L) + 1L] <- 0.25
  # Digits 0-9 -> 0.42 tokens/byte
  w[(48L:57L) + 1L] <- 0.42
  # UTF-8 multibyte bytes (0x80..0xFF) -> 0.34 tokens/byte (~1.02 / 3-byte Han char)
  w[(128L:255L) + 1L] <- 0.34
  w
})

.aisdk_token_calibration <- new.env(parent = emptyenv())

#' @keywords internal
get_token_calibration_factor <- function(session = NULL, model_id = NULL) {
  factor <- NULL
  if (!is.null(session) && inherits(session, "ChatSession")) {
    cal <- tryCatch(session$get_metadata("token_calibration", default = NULL), error = function(e) NULL)
    if (is.list(cal) && is.numeric(cal$factor) && length(cal$factor) == 1L && is.finite(cal$factor)) {
      if (is.null(model_id) || !nzchar(model_id %||% "") ||
          is.null(cal$model_id) || identical(cal$model_id, model_id)) {
        factor <- cal$factor
      }
    }
  }
  if (is.null(factor) && is.character(model_id) && length(model_id) == 1L && nzchar(model_id)) {
    cached <- .aisdk_token_calibration[[model_id]]
    if (is.numeric(cached) && length(cached) == 1L && is.finite(cached)) {
      factor <- cached
    }
  }
  if (is.null(factor) || !is.finite(factor)) {
    return(1.0)
  }
  max(1.0, min(1.60, as.numeric(factor)))
}

#' @keywords internal
update_token_calibration_factor <- function(session = NULL,
                                            model_id = NULL,
                                            raw_estimated = NULL,
                                            actual_input = NULL) {
  if (!is.numeric(raw_estimated) || length(raw_estimated) != 1L || !is.finite(raw_estimated) || raw_estimated < 100 ||
      !is.numeric(actual_input) || length(actual_input) != 1L || !is.finite(actual_input) || actual_input < 100) {
    return(invisible(NULL))
  }
  observed <- max(0.85, min(1.80, as.numeric(actual_input) / as.numeric(raw_estimated)))
  prev <- NULL
  samples <- 0L
  if (!is.null(session) && inherits(session, "ChatSession")) {
    cal <- tryCatch(session$get_metadata("token_calibration", default = NULL), error = function(e) NULL)
    if (is.list(cal) && is.numeric(cal$factor) && length(cal$factor) == 1L && is.finite(cal$factor) &&
        (is.null(model_id) || identical(cal$model_id, model_id))) {
      prev <- cal$factor
      samples <- as.integer(cal$samples %||% 0L)
    }
  } else if (is.character(model_id) && length(model_id) == 1L && nzchar(model_id)) {
    cached <- .aisdk_token_calibration[[model_id]]
    if (is.numeric(cached) && length(cached) == 1L && is.finite(cached)) {
      prev <- cached
    }
  }
  updated <- if (is.null(prev)) observed else 0.7 * prev + 0.3 * observed
  updated <- max(0.90, min(1.60, updated))
  if (!is.null(session) && inherits(session, "ChatSession")) {
    tryCatch(
      session$set_metadata("token_calibration", list(
        factor = updated,
        model_id = model_id %||% NULL,
        samples = samples + 1L
      )),
      error = function(e) NULL
    )
  }
  if (is.character(model_id) && length(model_id) == 1L && nzchar(model_id)) {
    .aisdk_token_calibration[[model_id]] <- updated
  }
  invisible(updated)
}

# A structure-aware rough estimate, not a provider tokenizer. Charges code/JSON
# punctuation, digits, and UTF-8 multibyte bytes separately from plain prose.
context_tokens <- function(value) {
  if (!length(value)) return(0)
  if (!is.character(value)) value <- safe_to_json(value)
  value <- value[!is.na(value)]
  if (!length(value)) return(0)
  text <- enc2utf8(paste(value, collapse = "\n"))
  if (!nzchar(text)) return(0)
  raw_bytes <- charToRaw(text)
  if (!length(raw_bytes)) return(0)
  sum(.aisdk_byte_token_weights[as.integer(raw_bytes) + 1L])
}

#' @keywords internal
estimate_session_context_tokens <- function(session) {
  data <- tryCatch(session$as_list(), error = function(e) NULL)
  if (is.null(data)) {
    return(NA_real_)
  }

  estimate_prompt_tokens(
    messages = data$history %||% list(),
    system = data$system_prompt %||% ""
  )
}

#' @keywords internal
infer_session_context_window <- function(provider, model_id) {
  candidates <- tolower(gateway_model_id_candidates(model_id %||% ""))
  slug <- if (length(candidates) > 0L) candidates[[length(candidates)]] else ""
  if (!nzchar(slug)) {
    return(NA_integer_)
  }

  if (grepl("^(gpt-4o|gpt-4\\.1|gpt-5)", slug)) {
    return(128000L)
  }
  if (grepl("^(o1|o3|o4)($|-)", slug)) {
    return(200000L)
  }
  if (grepl("^claude", slug)) {
    return(200000L)
  }
  if (grepl("^gemini", slug)) {
    return(1048576L)
  }
  if (grepl("^deepseek-v4", slug)) {
    return(1000000L)
  }
  if (grepl("^deepseek", slug)) {
    return(64000L)
  }
  if (grepl("^glm-(4|5)", slug)) {
    return(128000L)
  }
  if (grepl("^(qwen2\\.5|qwen3|qwq)", slug)) {
    return(128000L)
  }
  if (grepl("^kimi", slug)) {
    return(128000L)
  }
  if (grepl("^moonshot-v1-8k", slug)) {
    return(8000L)
  }
  if (grepl("^moonshot-v1-32k", slug)) {
    return(32000L)
  }
  if (grepl("^moonshot", slug)) {
    return(128000L)
  }

  NA_integer_
}

#' @keywords internal
get_context_regime_thresholds <- function() {
  defaults <- list(yellow = 0.35, orange = 0.60, red = 0.80)
  configured <- getOption("aisdk.context_regime_thresholds", defaults)
  if (!is.list(configured)) {
    configured <- defaults
  }
  configured <- utils::modifyList(defaults, configured)

  list(
    yellow = as.numeric(configured$yellow %||% defaults$yellow),
    orange = as.numeric(configured$orange %||% defaults$orange),
    red = as.numeric(configured$red %||% defaults$red)
  )
}

#' @keywords internal
classify_context_regime <- function(ratio, thresholds = get_context_regime_thresholds()) {
  if (is.null(ratio) || is.na(ratio) || !is.finite(ratio)) {
    return("unknown")
  }
  if (ratio >= thresholds$red) {
    return("red")
  }
  if (ratio >= thresholds$orange) {
    return("orange")
  }
  if (ratio >= thresholds$yellow) {
    return("yellow")
  }
  "green"
}

#' @keywords internal
default_context_recent_window <- function() {
  defaults <- list(green = Inf, yellow = 40L, orange = 24L, red = 12L, unknown = 40L)
  configured <- getOption("aisdk.context_recent_window", defaults)
  if (!is.list(configured)) {
    configured <- defaults
  }
  configured <- utils::modifyList(defaults, configured)
  configured
}

#' @keywords internal
recent_context_window_size <- function(regime) {
  windows <- default_context_recent_window()
  value <- windows[[regime %||% "unknown"]] %||% windows$unknown
  if (is.infinite(value)) {
    return(Inf)
  }
  as.integer(value)
}

#' @keywords internal
# TRUE for a message that is a tool result, across provider shapes: OpenAI /
# Gemini store it as role "tool"; Anthropic stores it as a user message whose
# content carries a tool_result block.
is_tool_result_message <- function(msg) {
  role <- msg$role %||% ""
  if (identical(role, "tool")) {
    return(TRUE)
  }
  if (identical(role, "user") && is.list(msg$content)) {
    return(any(vapply(
      msg$content,
      function(block) is.list(block) && identical(block$type %||% "", "tool_result"),
      logical(1)
    )))
  }
  FALSE
}

#' @keywords internal
message_tool_result_ids <- function(msg) {
  if (!is.list(msg)) return(character())
  role <- msg$role %||% ""
  if (identical(role, "tool")) {
    id <- msg$tool_call_id %||% ""
    if (is.character(id) && length(id) == 1L && nzchar(id)) return(id)
    return(character())
  }
  if (identical(role, "user") && is.list(msg$content)) {
    ids <- vapply(msg$content, function(block) {
      if (is.list(block) && identical(block$type %||% "", "tool_result")) {
        as.character(block$tool_use_id %||% "")
      } else {
        ""
      }
    }, character(1))
    return(unique(ids[nzchar(ids)]))
  }
  character()
}

#' @keywords internal
message_tool_use_ids <- function(msg) {
  if (!is.list(msg) || !identical(msg$role %||% "", "assistant")) {
    return(character())
  }
  ids <- character()
  if (is.list(msg$tool_calls) && length(msg$tool_calls) > 0L) {
    tc_ids <- vapply(msg$tool_calls, function(tc) {
      if (is.list(tc)) as.character(tc$id %||% "") else ""
    }, character(1))
    ids <- c(ids, tc_ids[nzchar(tc_ids)])
  }
  if (is.list(msg$content) && length(msg$content) > 0L) {
    blk_ids <- vapply(msg$content, function(block) {
      if (is.list(block) && identical(block$type %||% "", "tool_use")) {
        as.character(block$id %||% "")
      } else {
        ""
      }
    }, character(1))
    ids <- c(ids, blk_ids[nzchar(blk_ids)])
  }
  unique(ids)
}

#' @keywords internal
# Move a compaction trim boundary earlier so the kept window never orphans a
# tool-result message whose assistant tool_use turn was compacted away — both
# at the boundary and across multi-message tool chains (matching provider API
# invariants). Returns the adjusted count of compacted messages.
adjust_compacted_count_for_tool_pairs <- function(messages, compacted_count) {
  n <- length(messages)
  compacted_count <- max(0L, min(as.integer(compacted_count %||% 0L), n))
  if (compacted_count <= 0L || compacted_count >= n) {
    return(compacted_count)
  }

  # Step 1: Never start the kept tail with a tool-result message (even when
  # synthetic fixtures omit tool_call_id).
  while (compacted_count > 0L &&
         is_tool_result_message(messages[[compacted_count + 1L]])) {
    compacted_count <- compacted_count - 1L
  }
  if (compacted_count <= 0L) {
    return(0L)
  }

  # Step 2: Check ID closure across the ENTIRE kept range so multi-message tool
  # exchanges never leave an orphaned tool_result referencing a compacted tool_use.
  kept_indices <- seq.int(compacted_count + 1L, n)
  result_ids <- unique(unlist(lapply(messages[kept_indices], message_tool_result_ids), use.names = FALSE))
  if (length(result_ids) == 0L) {
    return(compacted_count)
  }
  use_ids <- unique(unlist(lapply(messages[kept_indices], message_tool_use_ids), use.names = FALSE))
  needed <- setdiff(result_ids, use_ids)
  if (length(needed) == 0L) {
    return(compacted_count)
  }

  i <- compacted_count
  while (i >= 1L && length(needed) > 0L) {
    msg_uses <- message_tool_use_ids(messages[[i]])
    if (any(msg_uses %in% needed)) {
      compacted_count <- i - 1L
      needed <- setdiff(needed, msg_uses)
      # Newly included messages between i and previous boundary could carry
      # additional tool_results; pull their dependencies in too.
      msg_res <- message_tool_result_ids(messages[[i]])
      if (length(msg_res) > 0L) {
        use_ids <- unique(c(use_ids, msg_uses))
        needed <- unique(c(needed, setdiff(msg_res, use_ids)))
      }
    }
    i <- i - 1L
  }

  # Re-verify leading message is not a tool_result after pulling earlier turns.
  while (compacted_count > 0L &&
         is_tool_result_message(messages[[compacted_count + 1L]])) {
    compacted_count <- compacted_count - 1L
  }
  compacted_count
}

#' @keywords internal
compute_effective_input_budget <- function(metrics) {
  window <- metrics$context_window %||% NA_real_
  if (is.null(window) || is.na(window) || !is.finite(window) || window <= 0) {
    return(Inf)
  }
  max_out <- metrics$max_output %||% NA_real_
  output_reserve <- if (!is.null(max_out) && !is.na(max_out) && is.finite(max_out) &&
                        max_out > 0 && max_out < window * 0.5) {
    max_out
  } else {
    min(4096, ceiling(window * 0.2))
  }
  margin <- min(1024, ceiling(window * 0.05))
  max(100, window - output_reserve - margin)
}

#' @keywords internal
# Dual-threshold compaction cut calculation: triggers on EITHER message-count
# overflow (length > recent_n) OR token pressure (red regime / >= 80% input
# budget), then walks backwards from the latest message keeping up to
# min(recent_n messages, 55% effective input tokens) while preserving clean
# turn boundaries and full tool_use/tool_result invariants.
calculate_compaction_cut <- function(messages,
                                     metrics = NULL,
                                     recent_n = Inf,
                                     calibration = 1.0) {
  n <- length(messages %||% list())
  if (n <= 1L) {
    return(0L)
  }
  effective_input <- compute_effective_input_budget(metrics)
  used_tokens <- metrics$used_tokens %||% NA_real_
  regime <- metrics$regime %||% "unknown"

  count_exceeded <- is.finite(recent_n) && n > recent_n
  token_exceeded <- is.finite(effective_input) && (
    identical(regime, "red") ||
      (!is.na(used_tokens) && is.finite(used_tokens) && used_tokens >= effective_input * 0.80)
  )
  if (!count_exceeded && !token_exceeded) {
    return(0L)
  }

  keep_msg_cap <- if (is.finite(recent_n)) max(1L, as.integer(recent_n)) else n
  keep_token_budget <- if (is.finite(effective_input)) {
    max(256, floor(effective_input * 0.55))
  } else {
    Inf
  }

  cal <- max(1.0, as.numeric(calibration %||% 1.0))
  kept_tokens <- 0
  keep_start <- n
  for (i in seq.int(n, 1L)) {
    msg_tok <- ceiling(estimate_prompt_tokens(list(messages[[i]])) * cal)
    kept_count <- n - i + 1L
    if (kept_count > keep_msg_cap) {
      break
    }
    if (kept_count > 1L && is.finite(keep_token_budget) && (kept_tokens + msg_tok > keep_token_budget)) {
      break
    }
    kept_tokens <- kept_tokens + msg_tok
    keep_start <- i
  }

  cut <- keep_start - 1L
  # Prefer starting the kept tail on a clean user turn rather than a standalone
  # assistant reply whose user prompt was compacted away.
  while (cut > 0L && cut < n - 1L) {
    first_kept <- messages[[cut + 1L]]
    if (identical(first_kept$role %||% "", "assistant") &&
        length(message_tool_use_ids(first_kept)) == 0L) {
      cut <- cut + 1L
    } else {
      break
    }
  }

  adjust_compacted_count_for_tool_pairs(messages, cut)
}

#' @keywords internal
normalize_context_state <- function(state = NULL) {
  defaults <- list(
    version = 1L,
    occupancy = list(
      estimated_prompt_tokens = NA_real_,
      context_window = NA_real_,
      ratio = NA_real_,
      status = "green"
    ),
    rolling_summary = "",
    active_facts = list(),
    decisions = list(),
    open_loops = list(),
    tool_digest = list(),
    object_cards = list(),
    artifact_cards = list(),
    context_handles = list(),
    sub_sessions = list(),
    route_decisions = list(),
    carryover = list(),
    transcript_segments = list(),
    retrieval_cache = list(),
    event_log = list(),
    compacted_message_count = 0L,
    compaction_failures = 0L,
    compaction_source = NULL,
    last_compaction_at = NULL
  )

  state <- state %||% list()
  if (!is.list(state)) {
    state <- list()
  }

  normalized <- utils::modifyList(defaults, state, keep.null = TRUE)
  replacement_fields <- c(
    "active_facts",
    "decisions",
    "open_loops",
    "tool_digest",
    "object_cards",
    "artifact_cards",
    "context_handles",
    "sub_sessions",
    "route_decisions",
    "carryover",
    "transcript_segments",
    "retrieval_cache",
    "event_log"
  )
  for (field in replacement_fields) {
    if (!is.null(state[[field]])) {
      normalized[[field]] <- state[[field]]
    }
  }
  normalized$version <- as.integer(normalized$version %||% 1L)
  normalized$rolling_summary <- as.character(normalized$rolling_summary %||% "")
  normalized$compacted_message_count <- as.integer(normalized$compacted_message_count %||% 0L)
  normalized$compaction_failures <- as.integer(normalized$compaction_failures %||% 0L)
  if (!is.null(normalized$occupancy$ratio) &&
      !is.na(normalized$occupancy$ratio) &&
      is.finite(normalized$occupancy$ratio)) {
    normalized$occupancy$status <- classify_context_regime(
      normalized$occupancy$ratio %||% NA_real_
    ) %||% (normalized$occupancy$status %||% "green")
  } else {
    normalized$occupancy$status <- normalized$occupancy$status %||% "green"
  }

  normalized
}

#' @keywords internal
append_context_event <- function(state, event_type, data = list()) {
  state <- normalize_context_state(state)
  event <- utils::modifyList(
    list(
      timestamp = as.character(Sys.time()),
      type = event_type
    ),
    data %||% list(),
    keep.null = TRUE
  )
  state$event_log <- c(state$event_log %||% list(), list(event))
  state
}

#' @keywords internal
create_context_state <- function(metrics = NULL,
                                 rolling_summary = "",
                                 active_facts = list(),
                                 decisions = list(),
                                 open_loops = list()) {
  state <- normalize_context_state(list(
    rolling_summary = rolling_summary,
    active_facts = active_facts,
    decisions = decisions,
    open_loops = open_loops
  ))

  if (!is.null(metrics)) {
    state$occupancy <- list(
      estimated_prompt_tokens = metrics$used_tokens %||% NA_real_,
      context_window = metrics$context_window %||% NA_real_,
      ratio = metrics$ratio %||% NA_real_,
      status = metrics$regime %||% "unknown"
    )
  }

  state
}

#' Trim text to a short preview for context display
#'
#' Part of the companion-package extension API (used by \pkg{aisdk.datatools}).
#' @param text Text to trim.
#' @param max_chars Maximum number of characters to keep.
#' @return A trimmed preview string.
#' @keywords internal
#' @export
trim_context_preview <- function(text, max_chars = 160L) {
  if (is.null(text) || !length(text)) {
    return("")
  }
  text <- as.character(text)
  text <- text[!is.na(text)]
  if (!length(text)) {
    return("")
  }
  text <- gsub("\\s+", " ", trimws(paste(text, collapse = " ")))
  if (!nzchar(text)) {
    return("")
  }
  if (nchar(text, type = "chars") <= max_chars) {
    return(text)
  }
  paste0(substr(text, 1L, max_chars - 3L), "...")
}

#' @keywords internal
compact_state_items <- function(items, max_items = 6L) {
  items <- items %||% list()
  if (length(items) == 0) {
    return(list())
  }

  labels <- character(0)
  compacted <- list()
  for (item in items) {
    label <- item$text %||% item$summary %||% ""
    label <- trim_context_preview(label, max_chars = 220L)
    if (!nzchar(label) || label %in% labels) {
      next
    }
    labels <- c(labels, label)
    item$text <- label
    compacted[[length(compacted) + 1L]] <- item
    if (length(compacted) >= max_items) {
      break
    }
  }

  compacted
}

#' @keywords internal
merge_state_items <- function(base_items, new_items, max_items = 6L) {
  base_items <- base_items %||% list()
  new_items <- new_items %||% list()
  compact_state_items(c(base_items, new_items), max_items = max_items)
}

#' @keywords internal
extract_recent_message_candidates <- function(messages,
                                              max_messages = 8L,
                                              allowed_roles = c("user", "assistant")) {
  messages <- messages %||% list()
  if (length(messages) == 0) {
    return(list())
  }

  subset_messages <- tail(messages, max_messages)
  candidates <- list()
  for (message in subset_messages) {
    role <- message$role %||% "unknown"
    if (!(role %in% allowed_roles)) {
      next
    }
    content <- context_message_content_text(message$content %||% "")
    if (!nzchar(trimws(content))) {
      next
    }
    parts <- unlist(strsplit(content, "\n|(?<=[\u3002\uff01\uff1f!?;\uff1b])|(?<=[.?!;])\\s+", perl = TRUE), use.names = FALSE)
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0) {
      next
    }
    for (part in parts) {
      normalized <- trim_context_preview(part, max_chars = 220L)
      if (!nzchar(normalized)) {
        next
      }
      candidates[[length(candidates) + 1L]] <- list(
        role = role,
        text = normalized
      )
    }
  }

  candidates
}

#' @keywords internal
candidate_matches_any <- function(text, patterns) {
  if (!nzchar(text %||% "") || length(patterns) == 0) {
    return(FALSE)
  }
  lower <- tolower(text)
  any(vapply(patterns, function(pattern) grepl(pattern, lower, perl = TRUE), logical(1)))
}

#' @keywords internal
build_active_facts <- function(session, state = NULL, messages = NULL, max_items = 6L) {
  state <- normalize_context_state(state)
  facts <- list()

  carryover <- state$carryover %||% list()
  if (!is.null(carryover$current_agent) && nzchar(carryover$current_agent %||% "")) {
    facts[[length(facts) + 1L]] <- list(
      text = sprintf("Current agent is `%s`.", carryover$current_agent),
      source = "carryover"
    )
  }
  if (!is.null(carryover$global_task) && nzchar(carryover$global_task %||% "")) {
    facts[[length(facts) + 1L]] <- list(
      text = sprintf("Global task: %s", trim_context_preview(carryover$global_task, max_chars = 180L)),
      source = "carryover"
    )
  }

  object_cards <- state$object_cards %||% list()
  if (length(object_cards) > 0) {
    cards <- utils::head(unname(object_cards), 3L)
    for (card in cards) {
      facts[[length(facts) + 1L]] <- list(
        text = sprintf("Live %s `%s`: %s", card$kind %||% "object", card$name %||% "<unnamed>", card$summary %||% ""),
        source = "object_card"
      )
    }
  }

  artifact_cards <- state$artifact_cards %||% list()
  if (length(artifact_cards) > 0) {
    cards <- utils::head(artifact_cards, 2L)
    for (card in cards) {
      facts[[length(facts) + 1L]] <- list(
        text = sprintf("Recent artifact `%s` came from `%s`.", basename(card$path %||% ""), card$tool %||% "tool"),
        source = "artifact_card"
      )
    }
  }

  tool_digest <- state$tool_digest %||% list()
  if (length(tool_digest) > 0) {
    digests <- utils::head(tool_digest, 2L)
    for (digest in digests) {
      facts[[length(facts) + 1L]] <- list(
        text = sprintf("Recent tool `%s` finished with status `%s`.", digest$tool %||% "tool", digest$status %||% "ok"),
        source = "tool_digest"
      )
    }
  }

  message_candidates <- extract_recent_message_candidates(messages, max_messages = 6L)
  fact_patterns <- c("\\bmust\\b", "\\bshould\\b", "\\bavoid\\b", "\\bdo not\\b", "\\bdon't\\b", "\u5fc5\u987b", "\u9700\u8981", "\u4e0d\u8981", "\u907f\u514d")
  for (candidate in message_candidates) {
    if (candidate_matches_any(candidate$text, fact_patterns)) {
      facts[[length(facts) + 1L]] <- list(
        text = candidate$text,
        source = paste0("message:", candidate$role)
      )
    }
  }

  compact_state_items(facts, max_items = max_items)
}

#' @keywords internal
build_decisions <- function(messages = NULL, max_items = 5L) {
  candidates <- extract_recent_message_candidates(messages, max_messages = 8L)
  decision_patterns <- c(
    "\\bwe will\\b", "\\bi will\\b", "\\blet's\\b", "\\buse\\b", "\\bprefer\\b",
    "\\badopt\\b", "\\brecommend\\b", "\\bchoose\\b", "\\bselected\\b", "\\bdecid",
    "\\bplan\\b", "\u6309\u8ba1\u5212", "\u91c7\u7528", "\u9009\u62e9", "\u51b3\u5b9a", "\u5f00\u59cb\u5b9e\u73b0", "\u4e0b\u4e00\u6b65"
  )

  decisions <- list()
  for (candidate in candidates) {
    if (candidate_matches_any(candidate$text, decision_patterns)) {
      decisions[[length(decisions) + 1L]] <- list(
        text = candidate$text,
        source = paste0("message:", candidate$role)
      )
    }
  }

  compact_state_items(decisions, max_items = max_items)
}

#' @keywords internal
build_open_loops <- function(state = NULL,
                             messages = NULL,
                             generation_result = NULL,
                             max_items = 5L) {
  state <- normalize_context_state(state)
  open_loops <- list()

  carryover <- state$carryover %||% list()
  if (!is.null(carryover$current_agent) && length(carryover$stack %||% list()) > 0) {
    current_task <- tail(carryover$stack, 1L)[[1]]$task %||% NULL
    if (!is.null(current_task) && nzchar(current_task)) {
      open_loops[[length(open_loops) + 1L]] <- list(
        text = sprintf("Current delegated task still in focus: %s", trim_context_preview(current_task, max_chars = 180L)),
        source = "carryover"
      )
    }
  }

  candidates <- extract_recent_message_candidates(messages, max_messages = 8L)
  open_patterns <- c(
    "\\bneed to\\b", "\\bnext step\\b", "\\bfollow up\\b", "\\blater\\b", "\\bremaining\\b",
    "\\bstill need\\b", "\\btodo\\b", "\\bto do\\b", "\u5f85", "\u540e\u7eed", "\u8fd8\u9700\u8981", "\u4e0b\u4e00\u6b65", "TODO"
  )
  for (candidate in candidates) {
    if (candidate_matches_any(candidate$text, open_patterns)) {
      open_loops[[length(open_loops) + 1L]] <- list(
        text = candidate$text,
        source = paste0("message:", candidate$role)
      )
    }
  }

  tool_results <- generation_result$all_tool_results %||% list()
  for (tool_result in tool_results) {
    if (isTRUE(tool_result$is_error)) {
      open_loops[[length(open_loops) + 1L]] <- list(
        text = sprintf("Resolve tool error in `%s`: %s", tool_result$name %||% "tool", trim_context_preview(tool_result$result %||% "", max_chars = 160L)),
        source = "tool_error"
      )
    }
  }

  compact_state_items(open_loops, max_items = max_items)
}

#' @keywords internal
llm_synthesize_working_memory <- function(session,
                                          state = NULL,
                                          messages = NULL,
                                          max_items = 3L,
                                          regime = NULL) {
  if (!context_llm_synthesis_enabled(session)) {
    return(NULL)
  }

  model_ref <- resolve_context_synthesis_model(session)
  if (is.null(model_ref)) {
    return(NULL)
  }
  policy <- resolve_context_synthesis_policy(session)
  current_regime <- regime %||% "green"
  if (identical(current_regime, "unknown")) {
    current_regime <- "green"
  }
  if (context_regime_rank(current_regime) < context_regime_rank(policy$min_regime)) {
    return(NULL)
  }

  state <- normalize_context_state(state)
  recent_messages <- tail(messages %||% list(), policy$recent_messages %||% 6L)
  message_lines <- vapply(recent_messages, function(message) {
    sprintf("%s: %s", message$role %||% "unknown", trim_context_preview(context_message_content_text(message$content %||% ""), max_chars = 180L))
  }, character(1))

  deterministic_lines <- c(
    if (length(state$active_facts) > 0) c("Deterministic active facts:", vapply(utils::head(state$active_facts, 4L), function(item) paste0("- ", item$text %||% ""), character(1))) else NULL,
    if (length(state$decisions) > 0) c("Deterministic decisions:", vapply(utils::head(state$decisions, 4L), function(item) paste0("- ", item$text %||% ""), character(1))) else NULL,
    if (length(state$open_loops) > 0) c("Deterministic open loops:", vapply(utils::head(state$open_loops, 4L), function(item) paste0("- ", item$text %||% ""), character(1))) else NULL
  )

  schema <- z_object(
    active_facts = z_array(z_string("Short fact statement")),
    decisions = z_array(z_string("Short decision statement")),
    open_loops = z_array(z_string("Short unresolved follow-up"))
  )

  prompt <- paste(c(
    "Summarize the conversation into compact working-memory items.",
    "Use the deterministic candidates as high-confidence hints. Only add concise items that improve continuity.",
    "",
    "Recent conversation:",
    message_lines,
    "",
    deterministic_lines
  ), collapse = "\n")

  result <- tryCatch(
    generate_object(
      model = model_ref,
      prompt = prompt,
      schema = schema,
      schema_name = "context_working_memory",
      temperature = policy$temperature %||% 0
    ),
    error = function(e) NULL
  )

  object <- result$object %||% NULL
  if (is.null(object) || !is.list(object)) {
    return(NULL)
  }

  normalize_items <- function(values, source) {
    values <- values %||% character(0)
    values <- as.character(values)
    values <- values[nzchar(trimws(values))]
    lapply(utils::head(values, policy$max_items %||% max_items), function(value) {
      list(text = trim_context_preview(value, max_chars = 220L), source = source)
    })
  }

  list(
    active_facts = normalize_items(object$active_facts, "llm_synthesis"),
    decisions = normalize_items(object$decisions, "llm_synthesis"),
    open_loops = normalize_items(object$open_loops, "llm_synthesis")
  )
}

#' @keywords internal
message_preview_text <- function(message, max_chars = 160L) {
  role <- message$role %||% "unknown"
  content <- trim_context_preview(context_message_content_text(message$content %||% ""), max_chars = max_chars)
  if (!nzchar(content) && !is.null(message$reasoning) && nzchar(message$reasoning)) {
    content <- trim_context_preview(message$reasoning, max_chars = max_chars)
  }
  if (!nzchar(content)) {
    content <- "(empty)"
  }
  sprintf("- %s: %s", role, content)
}

#' @keywords internal
compact_lines <- function(text, max_lines = 6L, max_chars_per_line = 180L) {
  text <- as.character(text %||% "")
  if (!nzchar(text)) {
    return(character(0))
  }

  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) {
    return(character(0))
  }

  lines <- vapply(lines, trim_context_preview, character(1), max_chars = max_chars_per_line)
  if (length(lines) > max_lines) {
    lines <- c(lines[seq_len(max_lines)], sprintf("... %d more line(s)", length(lines) - max_lines))
  }
  lines
}

#' @keywords internal
format_context_tool_call <- function(tool_name, args = list()) {
  if (length(args %||% list()) == 0) {
    return(sprintf("%s()", tool_name))
  }

  arg_parts <- vapply(names(args), function(arg_name) {
    value <- args[[arg_name]]
    rendered <- if (is.character(value) && length(value) == 1) {
      sprintf('"%s"', gsub('"', '\\"', value, fixed = TRUE))
    } else if (is.logical(value) && length(value) == 1) {
      if (isTRUE(value)) "TRUE" else "FALSE"
    } else {
      paste(deparse(value, width.cutoff = 500L), collapse = "")
    }
    sprintf("%s = %s", arg_name, rendered)
  }, character(1))

  sprintf("%s(%s)", tool_name, paste(arg_parts, collapse = ", "))
}

#' @keywords internal
context_symbol_inspection_hint <- function(object_name, object = NULL, kind = NULL) {
  resolved_kind <- kind %||% if (is.function(object)) "function" else "object"
  if (identical(resolved_kind, "function")) {
    list(
      kind = "function",
      primary_tool = "inspect_r_function",
      full_call = format_context_tool_call("inspect_r_function", list(name = object_name, detail = "full")),
      source_call = format_context_tool_call("get_r_source", list(name = object_name)),
      docs_call = format_context_tool_call("get_r_documentation", list(name = object_name, section = "summary"))
    )
  } else {
    list(
      kind = "object",
      primary_tool = "inspect_r_object",
      full_call = format_context_tool_call("inspect_r_object", list(name = object_name, detail = "full")),
      structured_call = format_context_tool_call("inspect_r_object", list(name = object_name, detail = "structured"))
    )
  }
}

.aisdk_compaction_guard <- new.env(parent = emptyenv())
.aisdk_compaction_guard$active <- FALSE

#' @keywords internal
sanitize_message_for_compaction <- function(message, max_preview_chars = 600L) {
  role <- message$role %||% "unknown"
  content <- message$content %||% ""
  if (is.list(content)) {
    pieces <- vapply(content, function(block) {
      if (!is.list(block)) return(as.character(block %||% ""))
      btype <- block$type %||% ""
      if (btype %in% c("image", "input_image", "image_url")) return("[image]")
      if (btype %in% c("document", "input_file")) return("[document]")
      if (btype %in% c("text", "input_text")) return(as.character(block$text %||% ""))
      if (identical(btype, "tool_result")) {
        inner <- sanitize_message_for_compaction(list(role = "tool", content = block$content), max_preview_chars)
        return(paste0("[tool_result] ", inner))
      }
      if (identical(btype, "tool_use")) {
        return(sprintf("[tool_use:%s]", block$name %||% "tool"))
      }
      ""
    }, character(1))
    text <- paste(pieces[nzchar(pieces)], collapse = " ")
  } else {
    text <- context_message_content_text(content)
  }
  if (!nzchar(trimws(text)) && !is.null(message$tool_calls) && length(message$tool_calls) > 0L) {
    names <- vapply(message$tool_calls, function(tc) tc$name %||% "tool", character(1))
    text <- paste0("Called tools: ", paste(names, collapse = ", "))
  }
  trim_context_preview(text, max_chars = max_preview_chars)
}

#' @keywords internal
extract_compaction_summary_body <- function(text) {
  raw <- trimws(as.character(text %||% ""))
  if (!nzchar(raw)) {
    return("")
  }
  # Strip optional <analysis>...</analysis> scratchpad and extract <summary>...</summary>
  # when the compaction model follows the structured prompt tags.
  if (grepl("<summary>", raw, ignore.case = TRUE)) {
    extracted <- sub("(?is).*<summary>\\s*(.*?)\\s*</summary>.*", "\\1", raw, perl = TRUE)
    if (!identical(extracted, raw) && nzchar(trimws(extracted))) {
      return(trimws(extracted))
    }
  }
  cleaned <- gsub("(?is)<analysis>.*?</analysis>", "", raw, perl = TRUE)
  trimws(cleaned)
}

#' @keywords internal
# Recall-first LLM summary of a compacted span: an opt-in upgrade over the
# deterministic compaction below. Supports O(delta) incremental folding when
# `previous_summary` is provided, strips media blocks, enforces a recursion
# guard and bounded output tokens, and attaches compaction usage_records for
# parent-turn cost accounting. Returns NULL on failure so callers fall back.
llm_compaction_summary <- function(messages,
                                   model,
                                   max_preview_chars = 600L,
                                   previous_summary = NULL,
                                   total_compacted = length(messages)) {
  if (isTRUE(.aisdk_compaction_guard$active)) {
    return(NULL)
  }
  .aisdk_compaction_guard$active <- TRUE
  on.exit(.aisdk_compaction_guard$active <- FALSE, add = TRUE)

  transcript <- paste(
    vapply(messages, function(m) {
      sprintf("[%s] %s", m$role %||% "?", sanitize_message_for_compaction(m, max_preview_chars = max_preview_chars))
    }, character(1)),
    collapse = "\n"
  )

  has_prev <- is.character(previous_summary) && length(previous_summary) == 1L && nzchar(trimws(previous_summary))
  prev_body <- if (has_prev) {
    sub("^Compacted [0-9]+ earlier message\\(s\\):?\\s*\n?", "", trimws(previous_summary))
  } else {
    ""
  }

  no_tools_preamble <- paste(
    "CRITICAL: Respond with plain text ONLY. Do NOT call any tools.",
    "Wrap your final concise note inside <summary>...</summary> tags (optional brief <analysis> before it will be stripped).",
    sep = "\n"
  )

  sections_spec <- paste(
    "Preserve exact details across these concise sections:",
    "1. Goals & Hard Constraints (exact codenames, rules, numeric limits, reporting requirements)",
    "2. Key Decisions & Parameters (chosen methods, exact numbers/thresholds, rejected alternatives)",
    "3. Files, Objects & Context Handles (exact filenames, R objects, handle_ids like result:...)",
    "4. Errors, Unresolved Bugs & Open Questions (exact bug IDs, affected lanes/components)",
    "5. Current Progress & Next Step",
    sep = "\n"
  )

  prompt <- if (has_prev && nzchar(prev_body)) {
    paste(
      no_tools_preamble,
      "",
      "Update the EXISTING SUMMARY below by folding in the NEWLY EVICTED MESSAGES.",
      "Preserve ALL still-valid codenames, rules, decisions, numeric thresholds, bug IDs, and handle IDs from the existing summary verbatim unless explicitly superseded. Discard redundant filler and repetitive logs.",
      "",
      sections_spec,
      "",
      "--- EXISTING SUMMARY ---",
      prev_body,
      "",
      "--- NEWLY EVICTED MESSAGES ---",
      transcript,
      sep = "\n"
    )
  } else {
    paste(
      no_tools_preamble,
      "",
      "Summarize the conversation span below into a compact, high-fidelity note that a future agent can continue from with zero loss of load-bearing details. Discard repetitive logs, filler, and pleasantries.",
      "",
      sections_spec,
      "",
      "--- CONVERSATION SPAN ---",
      transcript,
      sep = "\n"
    )
  }

  max_tok <- getOption("aisdk.compaction_max_tokens", 1024L)
  if (!is.numeric(max_tok) || length(max_tok) != 1L || !is.finite(max_tok) || max_tok < 128) {
    max_tok <- 1024L
  }
  max_tok <- as.integer(max_tok)

  run_once <- function(tok_limit) {
    generate_text(
      model = model,
      prompt = prompt,
      system = "You compress an agent's conversation history, maximizing recall of load-bearing constraints, IDs, parameters, and decisions over verbosity.",
      temperature = 0.2,
      max_tokens = tok_limit,
      tools = NULL,
      max_steps = 1L
    )
  }

  result <- run_once(max_tok)
  records <- result$usage_records %||% list()
  summary <- extract_compaction_summary_body(result$text %||% "")

  # If a reasoning model exhausted max_tokens before emitting visible text,
  # retry once with a larger output budget so compaction still succeeds.
  if (!nzchar(summary) &&
      identical(result$task_state$details$truncation_cause %||% NULL, "reasoning_exhausted_max_tokens") &&
      max_tok < 2048L) {
    retry_res <- run_once(2048L)
    records <- c(records, retry_res$usage_records %||% list())
    summary <- extract_compaction_summary_body(retry_res$text %||% "")
  }

  if (!nzchar(summary)) {
    return(NULL)
  }

  tagged_records <- lapply(records, function(rec) {
    if (is.list(rec)) rec$purpose <- "compaction"
    rec
  })
  out <- paste0("Compacted ", as.integer(total_compacted), " earlier message(s):\n", summary)
  attr(out, "usage_records") <- tagged_records
  attr(out, "compaction_source") <- "llm"
  out
}

#' @keywords internal
# Extract boilerplate-filtered, salience-scored lines from a message span so
# deterministic compaction preserves middle-span decisions, constraints, bug
# IDs, numeric thresholds, handle IDs, and user intent at near-zero latency.
extract_salient_span_lines <- function(messages,
                                       max_lines = 18L,
                                       max_chars_per_line = 220L) {
  messages <- messages %||% list()
  n_msgs <- length(messages)
  if (n_msgs == 0L) {
    return(character())
  }

  raw_entries <- list()
  for (idx in seq_len(n_msgs)) {
    msg <- messages[[idx]]
    role <- msg$role %||% "unknown"
    text <- sanitize_message_for_compaction(msg, max_preview_chars = 4000L)
    if (!nzchar(trimws(text))) next
    # Preserve original newlines from message content when available
    orig <- if (is.character(msg$content)) paste(msg$content[!is.na(msg$content)], collapse = "\n") else context_message_content_text(msg$content %||% "")
    if (!nzchar(trimws(orig))) orig <- text
    lines <- trimws(unlist(strsplit(orig, "\n", fixed = TRUE), use.names = FALSE))
    lines <- lines[nzchar(lines) & !grepl("^```", lines)]
    if (length(lines) == 0L) next
    # Inspect up to the first 12 lines per message for speed on huge logs
    lines <- utils::head(lines, 12L)
    for (li in seq_along(lines)) {
      ln <- lines[[li]]
      skel <- gsub("[0-9]+(\\.[0-9]+)?", "#", tolower(ln))
      skel <- gsub("\\s+", " ", trimws(skel))
      raw_entries[[length(raw_entries) + 1L]] <- list(
        msg_idx = idx,
        line_idx = li,
        role = role,
        line = trim_context_preview(ln, max_chars = max_chars_per_line),
        skeleton = skel
      )
    }
  }

  if (length(raw_entries) == 0L) {
    return(character())
  }

  # Count normalized line skeletons across the span to penalize repetitive
  # boilerplate (e.g., repeated QC headers, heartbeats, or code templates).
  skeletons <- vapply(raw_entries, function(e) e$skeleton, character(1))
  skel_counts <- table(skeletons)

  decision_pat <- "(?i)(\\b(decision|constraint|core_rule|rule|must|require|policy|switch|adopt|selected|chosen|prefer|avoid|do not|never)\\b|\u51b3\u5b9a|\u91c7\u7528|\u7ea6\u675f|\u5fc5\u987b|\u89c4\u5219|\u8981\u6c42)"
  bug_pat <- "(?i)(\\b(bug[-_#]?[0-9]+|unresolved|error|fail|failed|failure|critical|warning|fix|todo|fixme|issue|inflation|blocked)\\b|\u6545\u969c|\u62a5\u9519|\u672a\u89e3\u51b3|\u7f3a\u9677)"
  target_pat <- "(?i)(\\b(project|codename|target|parameter|threshold|cutoff|budget|limit|config|endpoint|format|handle_id)\\b|\u4ee3\u53f7|\u53c2\u6570|\u9608\u503c|\u6307\u6807)"
  assign_pat <- "[A-Za-z][A-Za-z0-9_.-]{1,32}\\s*=\\s*[^\\s,;]{1,40}"
  id_pat <- "\\b[A-Z]{2,}[A-Z0-9]*-[A-Z0-9-]+\\b"
  handle_pat <- "\\b(result|object|artifact|transcript):[A-Za-z0-9_.:-]+\\b"

  scores <- vapply(raw_entries, function(e) {
    ln <- e$line
    freq <- as.integer(skel_counts[[e$skeleton]])
    # Repeated template line across >= 3 occurrences -> boilerplate
    if (freq >= 3L) {
      return(-10)
    }
    s <- 0
    if (grepl(decision_pat, ln, perl = TRUE)) s <- s + 6
    if (grepl(bug_pat, ln, perl = TRUE)) s <- s + 6
    if (grepl(target_pat, ln, perl = TRUE)) s <- s + 5
    if (grepl(assign_pat, ln, perl = TRUE)) s <- s + 4
    if (grepl(id_pat, ln, perl = TRUE)) s <- s + 4
    if (grepl(handle_pat, ln, perl = TRUE)) s <- s + 5
    if (identical(e$role, "user") && e$line_idx == 1L) s <- s + 2
    if (identical(e$role, "assistant") && grepl("^Acknowledged\\b", ln, ignore.case = TRUE)) s <- s - 2
    if (identical(e$role, "tool") && s == 0) s <- s - 3
    s
  }, numeric(1))

  keep_idx <- which(scores >= 4)
  if (length(keep_idx) == 0L) {
    return(character())
  }

  # Deduplicate near-identical content (e.g. assistant echoing user's needle)
  ord <- keep_idx[order(-scores[keep_idx], vapply(raw_entries[keep_idx], function(e) e$msg_idx, integer(1)))]
  chosen <- integer()
  seen_norm <- character()
  for (k in ord) {
    norm <- tolower(gsub("[^a-z0-9]+", "", raw_entries[[k]]$line))
    # Skip if already subsumed by a higher-scored chosen line
    if (!nzchar(norm)) next
    dup <- any(vapply(seen_norm, function(sn) {
      identical(sn, norm) || (nchar(norm) >= 20L && (grepl(norm, sn, fixed = TRUE) || grepl(sn, norm, fixed = TRUE)))
    }, logical(1)))
    if (dup) next
    chosen <- c(chosen, k)
    seen_norm <- c(seen_norm, norm)
    if (length(chosen) >= max_lines) break
  }

  # Present chosen highlights in chronological order
  chosen <- chosen[order(vapply(raw_entries[chosen], function(e) e$msg_idx, integer(1)),
                         vapply(raw_entries[chosen], function(e) e$line_idx, integer(1)))]
  vapply(raw_entries[chosen], function(e) {
    sprintf("- [%s #%d] %s", e$role, e$msg_idx, e$line)
  }, character(1))
}

#' @keywords internal
summarize_message_span <- function(messages,
                                   max_messages = 8L,
                                   max_chars_per_message = 200L,
                                   max_total_chars = 1500L,
                                   allow_llm = TRUE,
                                   previous_summary = NULL,
                                   total_compacted = length(messages)) {
  messages <- messages %||% list()
  if (length(messages) == 0L) {
    return("")
  }

  # Opt-in recall-first LLM summary. Default (no model configured) keeps the
  # deterministic salience compaction below, so behavior is unchanged unless enabled.
  compaction_model <- if (isTRUE(allow_llm)) getOption("aisdk.compaction_model") else NULL
  if (!is.null(compaction_model)) {
    llm_summary <- tryCatch(
      llm_compaction_summary(
        messages = messages,
        model = compaction_model,
        previous_summary = previous_summary,
        total_compacted = total_compacted
      ),
      error = function(e) NULL
    )
    if (!is.null(llm_summary)) {
      return(llm_summary)
    }
  }

  n <- length(messages)
  header <- sprintf("Compacted %d earlier message(s). Key trajectory:", as.integer(total_compacted))

  if (n <= max_messages) {
    body_lines <- vapply(messages, message_preview_text, character(1), max_chars = max_chars_per_message)
    lines <- c(header, body_lines)
  } else {
    head_count <- min(2L, n)
    tail_count <- min(2L, n - head_count)
    head_lines <- vapply(messages[seq_len(head_count)], message_preview_text, character(1),
                         max_chars = max_chars_per_message)
    tail_lines <- vapply(tail(messages, tail_count), message_preview_text, character(1),
                         max_chars = max_chars_per_message)

    salient_budget <- max(6L, min(24L, as.integer(max_total_chars / 180L)))
    salient_lines <- extract_salient_span_lines(
      messages,
      max_lines = salient_budget,
      max_chars_per_line = max_chars_per_message
    )

    lines <- c(header, head_lines)
    if (length(salient_lines) > 0L) {
      lines <- c(
        lines,
        sprintf("Key facts & decisions preserved from %d compacted message(s):", n),
        salient_lines
      )
    } else {
      lines <- c(
        lines,
        sprintf("system: ... %d earlier message(s) omitted ...", n - head_count - tail_count)
      )
    }
    lines <- c(lines, tail_lines)
  }

  text <- paste(lines, collapse = "\n")
  if (nchar(text, type = "chars") > max_total_chars) {
    text <- paste0(substr(text, 1L, max_total_chars - 3L), "...")
  }
  attr(text, "compaction_source") <- "deterministic"
  text
}

#' @keywords internal
# Build chunked, searchable transcript segments for newly evicted messages so
# retrieval providers and `context_get(handle_id = "transcript:...", detail = "full")`
# can recall archived middle-span details on demand.
build_compacted_transcript_segments <- function(evicted_messages,
                                                start_msg_index = 1L,
                                                existing_segments = list(),
                                                chunk_size = 8L,
                                                max_segments = 16L,
                                                regime = "unknown") {
  evicted_messages <- evicted_messages %||% list()
  segments <- existing_segments %||% list()
  if (length(evicted_messages) == 0L) {
    return(segments)
  }

  n <- length(evicted_messages)
  chunk_size <- max(2L, as.integer(chunk_size))
  starts <- seq.int(1L, n, by = chunk_size)
  new_segs <- lapply(starts, function(s_idx) {
    e_idx <- min(n, s_idx + chunk_size - 1L)
    chunk <- evicted_messages[s_idx:e_idx]
    abs_start <- as.integer(start_msg_index) + s_idx - 1L
    abs_end <- as.integer(start_msg_index) + e_idx - 1L
    salient <- extract_salient_span_lines(chunk, max_lines = 10L, max_chars_per_line = 220L)
    previews <- vapply(chunk, message_preview_text, character(1), max_chars = 240L)
    summary_text <- if (length(salient) > 0L) {
      trim_context_preview(
        paste(c(sprintf("Messages %d-%d:", abs_start, abs_end), utils::head(salient, 5L)), collapse = " "),
        max_chars = 600L
      )
    } else {
      trim_context_preview(
        paste(c(sprintf("Messages %d-%d:", abs_start, abs_end), utils::head(previews, 3L)), collapse = " | "),
        max_chars = 600L
      )
    }
    detail_lines <- unique(c(
      sprintf("Archived transcript segment (messages %d-%d):", abs_start, abs_end),
      if (length(salient) > 0L) c("Key highlights:", salient) else NULL,
      "Message previews:",
      previews
    ))
    detail_text <- paste(detail_lines, collapse = "\n")
    if (nchar(detail_text, type = "chars") > 2400L) {
      detail_text <- paste0(substr(detail_text, 1L, 2397L), "...")
    }
    list(
      id = sprintf("seg_%03d_%03d", abs_start, abs_end),
      start_index = abs_start,
      end_index = abs_end,
      compacted_message_count = length(chunk),
      summary = summary_text,
      detail = detail_text,
      created_at = as.character(Sys.time()),
      regime = regime %||% "unknown"
    )
  })

  # Drop legacy single-blob segments that lacked an id when replacing with chunked segments
  segments <- Filter(function(seg) is.list(seg) && !is.null(seg$id), segments)
  existing_ids <- vapply(segments, function(seg) as.character(seg$id %||% ""), character(1))
  for (seg in new_segs) {
    if (!(seg$id %in% existing_ids)) {
      segments[[length(segments) + 1L]] <- seg
      existing_ids <- c(existing_ids, seg$id)
    }
  }
  if (length(segments) > max_segments) {
    # Retain earliest anchor segment plus most recent segments
    segments <- c(segments[1L], tail(segments, max_segments - 1L))
  }
  segments
}

#' @keywords internal
# Persist load-bearing facts, decisions, and open loops from messages being
# evicted into compaction so working_memory does not lose them.
merge_evicted_working_memory <- function(state, evicted_messages) {
  evicted_messages <- evicted_messages %||% list()
  if (length(evicted_messages) == 0L) {
    return(state)
  }
  salient <- extract_salient_span_lines(evicted_messages, max_lines = 12L, max_chars_per_line = 200L)
  if (length(salient) == 0L) {
    return(state)
  }
  clean_text <- sub("^- \\[[^]]+\\] ", "", salient)
  is_dec <- grepl("(?i)(decision|switch|adopt|selected|chosen|method|\u51b3\u5b9a|\u91c7\u7528)", clean_text, perl = TRUE)
  is_open <- grepl("(?i)(bug|unresolved|error|todo|fixme|open|remaining|\u672a\u89e3\u51b3|\u5f85)", clean_text, perl = TRUE)
  is_fact <- !is_dec & !is_open

  to_items <- function(texts) {
    lapply(texts, function(txt) list(text = txt, source = "compacted_history"))
  }
  if (any(is_fact)) {
    state$active_facts <- merge_state_items(to_items(clean_text[is_fact]), state$active_facts, max_items = 6L)
  }
  if (any(is_dec)) {
    state$decisions <- merge_state_items(to_items(clean_text[is_dec]), state$decisions, max_items = 5L)
  }
  if (any(is_open)) {
    state$open_loops <- merge_state_items(to_items(clean_text[is_open]), state$open_loops, max_items = 5L)
  }
  state
}

#' @keywords internal
context_object_card_limit <- function(regime) {
  defaults <- list(green = 5L, yellow = 4L, orange = 3L, red = 2L, unknown = 3L)
  configured <- getOption("aisdk.context_object_card_limit", defaults)
  if (!is.list(configured)) {
    configured <- defaults
  }
  configured <- utils::modifyList(defaults, configured)
  as.integer(configured[[regime %||% "unknown"]] %||% configured$unknown)
}

#' @keywords internal
build_context_tool_digest <- function(generation_result = NULL, max_items = 5L) {
  tool_results <- generation_result$all_tool_results %||% list()
  if (length(tool_results) == 0) {
    return(list())
  }

  digests <- lapply(seq_along(tool_results), function(i) {
    tr <- tool_results[[i]]
    preview_lines <- compact_lines(tr$result %||% "", max_lines = 4L)
    list(
      tool = tr$name %||% "unknown_tool",
      status = if (isTRUE(tr$is_error)) "error" else "ok",
      summary = if (length(preview_lines) > 0) {
        paste(preview_lines, collapse = "\n")
      } else {
        trim_context_preview(tr$result %||% "")
      },
      timestamp = as.character(Sys.time()),
      index = i
    )
  })

  if (length(digests) > max_items) {
    digests <- tail(digests, max_items)
  }
  digests
}

#' @keywords internal
build_context_artifact_cards <- function(generation_result = NULL, max_items = 8L) {
  tool_results <- generation_result$all_tool_results %||% list()
  if (length(tool_results) == 0) {
    return(list())
  }

  cards <- list()
  for (tr in tool_results) {
    artifacts <- attr(tr$raw_result %||% NULL, "aisdk_artifacts", exact = TRUE) %||% list()
    if (length(artifacts) == 0) {
      next
    }
    for (artifact in artifacts) {
      path <- artifact$path %||% artifact$uri %||% NULL
      if (is.null(path) || !nzchar(path)) {
        next
      }
      cards[[length(cards) + 1L]] <- list(
        tool = tr$name %||% "unknown_tool",
        path = path,
        type = tools::file_ext(path %||% ""),
        summary = trim_context_preview(sprintf("Artifact from %s: %s", tr$name %||% "tool", basename(path))),
        timestamp = as.character(Sys.time())
      )
    }
  }

  if (length(cards) > max_items) {
    cards <- tail(cards, max_items)
  }
  cards
}

#' @keywords internal
build_context_object_cards <- function(session, regime = "green") {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    return(list())
  }

  env <- session$get_envir()
  if (is.null(env) || !is.environment(env)) {
    return(list())
  }

  object_names <- ls(env, all.names = FALSE)
  object_names <- object_names[!grepl("^\\.", object_names)]
  if (length(object_names) == 0) {
    return(list())
  }

  limit <- context_object_card_limit(regime)
  if (length(object_names) > limit) {
    object_names <- object_names[seq_len(limit)]
  }

  cards <- lapply(object_names, function(object_name) {
    obj <- tryCatch(get(object_name, envir = env, inherits = FALSE), error = function(e) NULL)
    if (is.null(obj)) {
      return(NULL)
    }

    payload <- tryCatch(
      describe_semantic_object(obj, name = object_name, session = session),
      error = function(e) NULL
    )
    summary_text <- tryCatch(
      semantic_render_summary(obj, name = object_name, envir = env),
      error = function(e) sprintf("%s (%s)", object_name, paste(class(obj), collapse = ", "))
    )
    workflow_hint <- tryCatch(
      get_semantic_workflow_hint(obj, session = session),
      error = function(e) NULL
    )

    list(
      name = object_name,
      kind = if (is.function(obj)) "function" else "object",
      class = class(obj),
      adapter = payload$adapter %||% "generic",
      summary = trim_context_preview(summary_text, max_chars = 220L),
      workflow_hint = workflow_hint,
      accessors = payload$accessors %||% character(0),
      task_tags = unique(c(
        if (is.function(obj)) c("function", "code", "inspect") else c("object", "data", "inspect"),
        if (length(workflow_hint$steps %||% character(0)) > 0) c("plan", "inspect") else character(0),
        if (length(payload$accessors %||% character(0)) > 0) c("code", "function") else character(0)
      )),
      inspection_hint = context_symbol_inspection_hint(object_name, obj),
      updated_at = as.character(Sys.time())
    )
  })

  cards <- Filter(Negate(is.null), cards)
  stats::setNames(cards, vapply(cards, function(card) card$name, character(1)))
}

#' @keywords internal
apply_context_card_updates_from_r_tools <- function(state, generation_result = NULL) {
  state <- normalize_context_state(state)
  tool_calls <- generation_result$all_tool_calls %||% list()
  tool_results <- generation_result$all_tool_results %||% list()
  if (length(tool_calls) == 0 || length(tool_results) == 0) {
    return(state)
  }

  calls_by_id <- setNames(tool_calls, vapply(tool_calls, function(tc) tc$id %||% "", character(1)))
  cards <- state$object_cards %||% list()
  updated_count <- 0L

  for (tool_result in tool_results) {
    if (!(tool_result$name %in% c("inspect_r_object", "inspect_r_function", "get_r_documentation", "get_r_source"))) {
      next
    }
    tool_call <- calls_by_id[[tool_result$id %||% ""]]
    if (is.null(tool_call)) {
      next
    }
    symbol_name <- tool_call$arguments$name %||% NULL
    if (is.null(symbol_name) || !nzchar(symbol_name)) {
      next
    }

    if (is.null(cards[[symbol_name]])) {
      cards[[symbol_name]] <- list(
        name = symbol_name,
        kind = if (identical(tool_result$name, "inspect_r_function") || identical(tool_result$name, "get_r_source") || identical(tool_result$name, "get_r_documentation")) "function" else "object",
        class = character(0),
        adapter = "unknown",
        summary = "",
        workflow_hint = NULL,
        accessors = character(0),
        inspection_hint = context_symbol_inspection_hint(symbol_name, kind = if (identical(tool_result$name, "inspect_r_function") || identical(tool_result$name, "get_r_source") || identical(tool_result$name, "get_r_documentation")) "function" else "object"),
        updated_at = as.character(Sys.time())
      )
    }

    preview <- if (!is.null(tool_result$raw_result) && is.list(tool_result$raw_result)) {
      trim_context_preview(safe_to_json(tool_result$raw_result, auto_unbox = TRUE), max_chars = 280L)
    } else {
      paste(compact_lines(tool_result$result %||% "", max_lines = 5L, max_chars_per_line = 140L), collapse = "\n")
    }

    cards[[symbol_name]]$last_inspection <- list(
      tool = tool_result$name,
      detail = tool_call$arguments$detail %||% tool_call$arguments$section %||% "default",
      preview = preview,
      timestamp = as.character(Sys.time())
    )
    cards[[symbol_name]]$updated_at <- as.character(Sys.time())
    if (identical(tool_result$name, "inspect_r_object") && nzchar(preview)) {
      cards[[symbol_name]]$summary <- trim_context_preview(preview, max_chars = 220L)
      cards[[symbol_name]]$inspection_hint <- context_symbol_inspection_hint(symbol_name, kind = "object")
    }
    if (identical(tool_result$name, "inspect_r_function") || identical(tool_result$name, "get_r_source") || identical(tool_result$name, "get_r_documentation")) {
      cards[[symbol_name]]$kind <- "function"
      cards[[symbol_name]]$inspection_hint <- context_symbol_inspection_hint(symbol_name, kind = "function")
    }
    updated_count <- updated_count + 1L
  }

  state$object_cards <- cards
  if (updated_count > 0) {
    state <- append_context_event(
      state,
      "object_cards_tool_enriched",
      list(count = as.character(updated_count))
    )
  }

  state
}

#' @keywords internal
build_context_carryover <- function(session) {
  if (is.null(session) || !inherits(session, "SharedSession")) {
    return(list())
  }

  ctx <- tryCatch(session$get_context(), error = function(e) NULL)
  if (is.null(ctx) || !is.list(ctx)) {
    return(list())
  }

  list(
    current_agent = ctx$current_agent %||% NULL,
    depth = ctx$depth %||% 0L,
    global_task = ctx$global_task %||% NULL,
    stack = ctx$stack %||% list()
  )
}

#' @keywords internal
render_context_state_block <- function(state,
                                       max_active_facts = 4L,
                                       max_decisions = 4L,
                                       max_open_loops = 4L,
                                       max_tool_digests = 4L,
                                       max_artifact_cards = 4L,
                                       max_object_cards = 3L,
                                       max_events = 4L) {
  state <- normalize_context_state(state)
  lines <- c("[STRUCTURED CONTEXT STATE]")

  carryover <- state$carryover %||% list()
  if (length(carryover) > 0 && (!is.null(carryover$current_agent) || length(carryover$stack %||% list()) > 0)) {
    lines <- c(lines, "Carryover state:")
    if (!is.null(carryover$current_agent) && nzchar(carryover$current_agent)) {
      lines <- c(lines, sprintf("- current_agent: %s", carryover$current_agent))
    }
    if (!is.null(carryover$global_task) && nzchar(carryover$global_task %||% "")) {
      lines <- c(lines, sprintf("- global_task: %s", trim_context_preview(carryover$global_task, max_chars = 160L)))
    }
    lines <- c(lines, sprintf("- depth: %s", as.integer(carryover$depth %||% 0L)))
    if (length(carryover$stack %||% list()) > 0) {
      stack_preview <- vapply(utils::head(carryover$stack, 3L), function(item) {
        sprintf("%s:%s", item$agent %||% "agent", trim_context_preview(item$task %||% "", max_chars = 60L))
      }, character(1))
      lines <- c(lines, paste0("- stack: ", paste(stack_preview, collapse = " -> ")))
    }
  }

  if (length(state$active_facts) > 0) {
    lines <- c(lines, "Active facts:")
    facts <- utils::head(state$active_facts, max_active_facts)
    lines <- c(lines, vapply(facts, function(item) paste0("- ", item$text %||% ""), character(1)))
  }

  if (length(state$decisions) > 0) {
    lines <- c(lines, "Decisions:")
    decisions <- utils::head(state$decisions, max_decisions)
    lines <- c(lines, vapply(decisions, function(item) paste0("- ", item$text %||% ""), character(1)))
  }

  if (length(state$open_loops) > 0) {
    lines <- c(lines, "Open loops:")
    loops <- utils::head(state$open_loops, max_open_loops)
    lines <- c(lines, vapply(loops, function(item) paste0("- ", item$text %||% ""), character(1)))
  }

  if (length(state$tool_digest) > 0) {
    lines <- c(lines, "Recent tool digests:")
    digests <- tail(state$tool_digest, max_tool_digests)
    for (digest in digests) {
      lines <- c(lines, sprintf("- %s [%s]", digest$tool %||% "tool", digest$status %||% "ok"))
      digest_lines <- compact_lines(digest$summary %||% "", max_lines = 3L, max_chars_per_line = 160L)
      lines <- c(lines, paste0("  ", digest_lines))
    }
  }

  if (length(state$artifact_cards) > 0) {
    lines <- c(lines, "Recent artifacts:")
    cards <- tail(state$artifact_cards, max_artifact_cards)
    for (card in cards) {
      lines <- c(lines, sprintf("- %s (%s)", basename(card$path %||% ""), card$tool %||% "tool"))
    }
  }

  if (length(state$object_cards) > 0) {
    lines <- c(lines, "Live object cards:")
    cards <- utils::head(unname(state$object_cards), max_object_cards)
    for (card in cards) {
      class_text <- paste(card$class %||% character(0), collapse = ", ")
      lines <- c(lines, sprintf("- %s [%s] via %s", card$name %||% "<unnamed>", class_text, card$adapter %||% "generic"))
      if (nzchar(card$summary %||% "")) {
        lines <- c(lines, paste0("  ", card$summary))
      }
      hint <- card$workflow_hint %||% NULL
      if (is.list(hint) && length(hint$steps %||% character(0)) > 0) {
        lines <- c(lines, paste0("  workflow: ", paste(utils::head(hint$steps, 3L), collapse = " -> ")))
      }
      inspect_hint <- card$inspection_hint %||% NULL
      if (is.list(inspect_hint) && nzchar(inspect_hint$full_call %||% "")) {
        lines <- c(lines, paste0("  deep inspect: ", inspect_hint$full_call))
      }
      if (is.list(inspect_hint) && nzchar(inspect_hint$source_call %||% "")) {
        lines <- c(lines, paste0("  source: ", inspect_hint$source_call))
      }
      if (is.list(inspect_hint) && nzchar(inspect_hint$docs_call %||% "")) {
        lines <- c(lines, paste0("  docs: ", inspect_hint$docs_call))
      }
      last_inspection <- card$last_inspection %||% NULL
      if (is.list(last_inspection) && nzchar(last_inspection$preview %||% "")) {
        lines <- c(lines, paste0("  last inspection: ", trim_context_preview(last_inspection$preview, max_chars = 180L)))
      }
    }
  }

  if (length(state$context_handles) > 0) {
    lines <- c(
      lines,
      "Available context handles:",
      "Use context_search() to find handles, context_get() for bounded detail, and object_peek() before requesting full live objects."
    )
    handles <- utils::head(state$context_handles, 8L)
    for (handle in handles) {
      lines <- c(lines, sprintf("- %s [%s] %s", handle$id %||% "", handle$kind %||% "", handle$title %||% ""))
      if (nzchar(handle$summary %||% "")) {
        lines <- c(lines, paste0("  ", handle$summary))
      }
      if (nzchar(handle$accessor %||% "")) {
        lines <- c(lines, paste0("  accessor: ", handle$accessor))
      }
    }
  }

  if (length(state$event_log) > 0) {
    lines <- c(lines, "Recent context events:")
    events <- tail(state$event_log, max_events)
    for (event in events) {
      details <- setdiff(names(event), c("timestamp", "type"))
      detail_preview <- ""
      if (length(details) > 0) {
        snippets <- vapply(details[seq_len(min(length(details), 2L))], function(name) {
          sprintf("%s=%s", name, trim_context_preview(as.character(event[[name]] %||% ""), max_chars = 40L))
        }, character(1))
        detail_preview <- paste(snippets, collapse = ", ")
      }
      lines <- c(lines, sprintf("- %s%s", event$type %||% "event", if (nzchar(detail_preview)) paste0(" (", detail_preview, ")") else ""))
    }
  }

  retrieval_cache <- state$retrieval_cache %||% list()
  ranked_hits <- retrieval_cache$ranked_hits %||% list()
  if (length(ranked_hits) > 0) {
    lines <- c(lines, "Ranked retrieval hits:")
    if (nzchar(retrieval_cache$query %||% "")) {
      lines <- c(lines, paste0("- query: ", retrieval_cache$query))
    }
    for (hit in ranked_hits) {
      provider <- hit$provider %||% "provider"
      title <- hit$title %||% hit$summary %||% "retrieval hit"
      lines <- c(lines, sprintf("- [%s | score=%.2f] %s", provider, hit$score %||% 0, title))
      if (nzchar(hit$summary %||% "")) {
        lines <- c(lines, paste0("  ", hit$summary))
      }
      if (nzchar(hit$preview %||% "")) {
        lines <- c(lines, paste0("  ", hit$preview))
      }
      if (length(hit$workflow_steps %||% character(0)) > 0) {
        lines <- c(lines, paste0("  workflow: ", paste(utils::head(hit$workflow_steps, 3L), collapse = " -> ")))
      }
      if (length(hit$accessors %||% character(0)) > 0) {
        lines <- c(lines, paste0("  accessors: ", paste(utils::head(hit$accessors, 4L), collapse = ", ")))
      }
    }
  }

  if (length(lines) <= 1) {
    return("")
  }

  paste(lines, collapse = "\n")
}

#' @keywords internal
synthesize_context_state <- function(session,
                                     state = NULL,
                                     generation_result = NULL,
                                     metrics = NULL,
                                     messages = NULL) {
  state <- normalize_context_state(state)
  regime <- metrics$regime %||% state$occupancy$status %||% "green"

  if (!is.null(generation_result)) {
    tool_digest <- build_context_tool_digest(generation_result)
    artifact_cards <- build_context_artifact_cards(generation_result)
    if (length(tool_digest) > 0) {
      state$tool_digest <- tool_digest
      state <- append_context_event(
        state,
        "tool_digest_refreshed",
        list(count = as.character(length(tool_digest)))
      )
    }
    if (length(artifact_cards) > 0) {
      state$artifact_cards <- artifact_cards
      state <- append_context_event(
        state,
        "artifact_cards_refreshed",
        list(count = as.character(length(artifact_cards)))
      )
    }
  }

  object_cards <- build_context_object_cards(session, regime = regime)
  if (length(object_cards) > 0) {
    state$object_cards <- object_cards
    state <- append_context_event(
      state,
      "object_cards_refreshed",
      list(count = as.character(length(object_cards)))
    )
  } else {
    state$object_cards <- list()
  }
  state <- apply_context_card_updates_from_r_tools(state, generation_result = generation_result)

  execution_log <- collect_execution_log(session = session, generation_result = generation_result)
  if (length(execution_log) > 0) {
    state$execution_log <- execution_log
    state <- append_context_event(
      state,
      "execution_log_refreshed",
      list(count = as.character(length(execution_log)))
    )
  }

  system_info <- collect_system_info()
  if (length(system_info) > 0) {
    state$system_info <- system_info
    state <- append_context_event(
      state,
      "system_info_refreshed",
      list(os = system_info$os$type %||% "unknown")
    )
  }

  runtime_state <- collect_runtime_state(session = session)
  if (length(runtime_state) > 0) {
    state$runtime_state <- runtime_state
    state <- append_context_event(
      state,
      "runtime_state_refreshed",
      list(
        connections = as.character(length(runtime_state$connections %||% list())),
        packages = as.character(length(runtime_state$loaded_packages %||% character(0)))
      )
    )
  }

  carryover <- build_context_carryover(session)
  state$carryover <- carryover
  if (length(carryover) > 0) {
    state <- append_context_event(
      state,
      "carryover_refreshed",
      list(
        current_agent = carryover$current_agent %||% "",
        depth = as.character(carryover$depth %||% 0L)
      )
    )
  }

  if (!is.null(metrics)) {
    state$occupancy <- list(
      estimated_prompt_tokens = metrics$used_tokens %||% NA_real_,
      context_window = metrics$context_window %||% NA_real_,
      ratio = metrics$ratio %||% NA_real_,
      status = metrics$regime %||% "unknown"
    )
    state <- append_context_event(
      state,
      "occupancy_updated",
      list(
        regime = metrics$regime %||% "unknown",
        used_tokens = as.character(round(metrics$used_tokens %||% NA_real_))
      )
    )
  }

  compacted_facts <- Filter(function(x) is.list(x) && identical(x$source %||% "", "compacted_history"), state$active_facts)
  compacted_decisions <- Filter(function(x) is.list(x) && identical(x$source %||% "", "compacted_history"), state$decisions)
  compacted_loops <- Filter(function(x) is.list(x) && identical(x$source %||% "", "compacted_history"), state$open_loops)

  state$active_facts <- merge_state_items(
    compacted_facts,
    build_active_facts(session, state = state, messages = messages),
    max_items = 6L
  )
  state$decisions <- merge_state_items(
    compacted_decisions,
    build_decisions(messages = messages),
    max_items = 5L
  )
  state$open_loops <- merge_state_items(
    compacted_loops,
    build_open_loops(state = state, messages = messages, generation_result = generation_result),
    max_items = 5L
  )
  state$context_handles <- list_context_handles(session, state = state, persist = FALSE)

  llm_memory <- llm_synthesize_working_memory(
    session,
    state = state,
    messages = messages,
    regime = regime
  )
  if (!is.null(llm_memory)) {
    state$active_facts <- merge_state_items(state$active_facts, llm_memory$active_facts, max_items = 6L)
    state$decisions <- merge_state_items(state$decisions, llm_memory$decisions, max_items = 5L)
    state$open_loops <- merge_state_items(state$open_loops, llm_memory$open_loops, max_items = 5L)
    state <- append_context_event(
      state,
      "working_memory_llm_enriched",
      list(
        active_facts = as.character(length(llm_memory$active_facts %||% list())),
        decisions = as.character(length(llm_memory$decisions %||% list())),
        open_loops = as.character(length(llm_memory$open_loops %||% list()))
      )
    )
  }

  state <- append_context_event(
    state,
    "working_memory_refreshed",
    list(
      active_facts = as.character(length(state$active_facts)),
      decisions = as.character(length(state$decisions)),
      open_loops = as.character(length(state$open_loops))
    )
  )

  stored_recoveries <- record_project_memory_recoveries(session, generation_result = generation_result)
  if (stored_recoveries > 0) {
    state <- append_context_event(
      state,
      "project_memory_fix_stored",
      list(count = as.character(stored_recoveries))
    )
  }

  state
}

#' @keywords internal
resolve_project_memory_root <- function(session) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    return(NULL)
  }

  candidates <- list(
    session$get_metadata("project_memory_root", default = NULL),
    session$get_metadata("console_startup_dir", default = NULL)
  )
  candidates <- Filter(function(x) is.character(x) && length(x) >= 1 && !all(is.na(x)) && any(nzchar(x)), candidates)
  if (length(candidates) == 0) {
    return(NULL)
  }
  candidates <- unique(unlist(candidates, use.names = FALSE))
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  if (length(candidates) == 0) {
    return(NULL)
  }
  candidates <- candidates[dir.exists(candidates)]
  if (length(candidates) == 0) {
    return(NULL)
  }
  normalizePath(candidates[[1]], winslash = "/", mustWork = TRUE)
}

#' @keywords internal
build_project_memory_query <- function(messages = NULL, state = NULL) {
  messages <- messages %||% list()
  state <- normalize_context_state(state)

  user_messages <- Filter(function(msg) identical(msg$role %||% "", "user"), messages)
  if (length(user_messages) > 0) {
    latest <- normalize_retrieval_query(tail(user_messages, 1L)[[1]]$content %||% "")
    if (nzchar(latest)) {
      return(latest)
    }
  }

  if (length(state$open_loops) > 0) {
    return(normalize_retrieval_query(state$open_loops[[1]]$text %||% ""))
  }
  if (length(state$decisions) > 0) {
    return(normalize_retrieval_query(state$decisions[[1]]$text %||% ""))
  }
  ""
}

#' @keywords internal
normalize_retrieval_query <- function(text) {
  text <- tolower(trimws(text %||% ""))
  text <- gsub("[^[:alnum:]\u4e00-\u9f8d]+", " ", text, perl = TRUE)
  tokens <- strsplit(text, "\\s+")[[1]]
  stopwords <- c(
    "the", "a", "an", "and", "or", "for", "with", "from", "that", "this",
    "can", "you", "please", "just", "into", "when", "what", "will",
    "need", "later", "step", "use", "using", "results", "result"
  )
  tokens <- tokens[nzchar(tokens)]
  tokens <- tokens[!(tokens %in% stopwords)]
  if (length(tokens) == 0) {
    return("")
  }
  paste(utils::head(tokens, 4L), collapse = " ")
}

#' @keywords internal
retrieval_query_tokens <- function(query) {
  query <- normalize_retrieval_query(query)
  if (!nzchar(query)) {
    return(character(0))
  }
  strsplit(query, "\\s+")[[1]]
}

#' @keywords internal
retrieval_text_matches <- function(text, query, min_hits = 1L) {
  text <- tolower(text %||% "")
  tokens <- retrieval_query_tokens(query)
  if (length(tokens) == 0 || !nzchar(text)) {
    return(FALSE)
  }
  hits <- sum(vapply(tokens, function(token) grepl(token, text, fixed = TRUE), logical(1)))
  hits >= min_hits
}

#' @keywords internal
detect_query_task_signals <- function(query) {
  query <- tolower(query %||% "")
  signals <- character(0)

  if (grepl("error|fail|debug|trace|fix|broken|exception|warning", query)) {
    signals <- c(signals, "debug", "error", "runtime", "execution")
  }
  if (grepl("next|todo|follow up|follow-up|remaining|pending|later", query)) {
    signals <- c(signals, "next", "todo", "state")
  }
  if (grepl("decid|choose|adopt|prefer|plan", query)) {
    signals <- c(signals, "decision", "plan")
  }
  if (grepl("artifact|file|output|report|plot|png|pdf", query)) {
    signals <- c(signals, "artifact", "output", "file")
  }
  if (grepl("inspect|assay|metadata|cluster|dimension|reduceddim|coldata|rowdata|data", query)) {
    signals <- c(signals, "inspect", "data")
  }
  if (grepl("function|source|docs|documentation|method|accessor|code|script", query)) {
    signals <- c(signals, "function", "code", "inspect")
  }
  if (grepl("context|state|agent|task|system|environment|model|device|runtime", query)) {
    signals <- c(signals, "context", "state", "task", "runtime", "system")
  }
  if (grepl("memory|cpu|performance|timing|speed|slow", query)) {
    signals <- c(signals, "performance", "system", "memory")
  }
  if (grepl("connection|database|file|io|graphics|device", query)) {
    signals <- c(signals, "connection", "io", "runtime", "device")
  }
  if (grepl("package|library|search|path|option|setting", query)) {
    signals <- c(signals, "packages", "runtime", "settings", "environment")
  }
  if (grepl("execution|run|execute|command|result", query)) {
    signals <- c(signals, "execution", "runtime")
  }
  if (grepl("os|platform|version|r version", query)) {
    signals <- c(signals, "os", "version", "system")
  }

  unique(signals)
}

#' @keywords internal
task_signal_alignment <- function(candidate_tags, query_signals) {
  candidate_tags <- unique(candidate_tags %||% character(0))
  query_signals <- unique(query_signals %||% character(0))
  if (length(candidate_tags) == 0 || length(query_signals) == 0) {
    return(0)
  }
  sum(candidate_tags %in% query_signals) / length(query_signals)
}

#' @keywords internal
get_retrieval_runtime_config <- function(session) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    return(normalize_context_management_config(list()))
  }
  get_context_management_config_impl(session)
}

#' @keywords internal
retrieval_reranking_enabled <- function(session = NULL) {
  cfg <- get_retrieval_runtime_config(session)
  isTRUE(cfg$retrieval_reranking)
}

#' @keywords internal
resolve_retrieval_reranking_model <- function(session = NULL) {
  cfg <- get_retrieval_runtime_config(session)
  cfg$retrieval_reranking_model %||% NULL
}

#' @keywords internal
resolve_retrieval_reranking_policy <- function(session = NULL) {
  cfg <- get_retrieval_runtime_config(session)
  cfg$retrieval_reranking_policy %||% normalize_retrieval_reranking_policy()
}

#' @keywords internal
parse_retrieval_timestamp <- function(x) {
  if (is.null(x) || !nzchar(trimws(x %||% ""))) {
    return(NA)
  }
  parsed <- suppressWarnings(as.POSIXct(x, tz = "UTC"))
  if (is.na(parsed)) {
    parsed <- suppressWarnings(as.POSIXct(x))
  }
  parsed
}

#' @keywords internal
compute_retrieval_match_stats <- function(text, query) {
  tokens <- retrieval_query_tokens(query)
  haystack <- tolower(text %||% "")
  if (length(tokens) == 0 || !nzchar(haystack)) {
    return(list(token_hits = 0L, token_total = max(length(tokens), 1L), exact_query = FALSE))
  }
  token_hits <- sum(vapply(tokens, function(token) grepl(token, haystack, fixed = TRUE), logical(1)))
  exact_query <- grepl(normalize_retrieval_query(query), haystack, fixed = TRUE)
  list(
    token_hits = as.integer(token_hits),
    token_total = as.integer(max(length(tokens), 1L)),
    exact_query = isTRUE(exact_query)
  )
}

#' @keywords internal
retrieval_bigrams <- function(query) {
  tokens <- retrieval_query_tokens(query)
  if (length(tokens) < 2) {
    return(character(0))
  }
  vapply(seq_len(length(tokens) - 1L), function(i) paste(tokens[[i]], tokens[[i + 1L]], collapse = " "), character(1))
}

#' @keywords internal
compute_bigram_hits <- function(text, query) {
  bigrams <- retrieval_bigrams(query)
  haystack <- tolower(text %||% "")
  if (length(bigrams) == 0 || !nzchar(haystack)) {
    return(0L)
  }
  sum(vapply(bigrams, function(bg) grepl(bg, haystack, fixed = TRUE), logical(1)))
}

#' @keywords internal
score_retrieval_candidate <- function(candidate, query, cfg, provider_rank = 999L) {
  policy <- cfg$retrieval_scoring_policy %||% default_retrieval_scoring_policy()
  provider <- candidate$provider %||% "unknown"
  provider_weight <- policy$provider_weights[[provider]] %||% 1.0
  title_text <- candidate$title %||% ""
  summary_text <- candidate$summary %||% ""
  preview_text <- candidate$preview %||% ""
  workflow_text <- paste(candidate$workflow_steps %||% character(0), collapse = " ")
  accessor_text <- paste(candidate$accessors %||% character(0), collapse = " ")
  text <- paste(title_text, summary_text, preview_text, collapse = " ")

  stats <- compute_retrieval_match_stats(text, query)
  title_stats <- compute_retrieval_match_stats(title_text, query)
  summary_stats <- compute_retrieval_match_stats(summary_text, query)
  preview_stats <- compute_retrieval_match_stats(preview_text, query)
  token_ratio <- stats$token_hits / stats$token_total
  title_ratio <- title_stats$token_hits / title_stats$token_total
  summary_ratio <- summary_stats$token_hits / summary_stats$token_total
  preview_ratio <- preview_stats$token_hits / preview_stats$token_total
  bigram_hits <- compute_bigram_hits(text, query)
  bigram_total <- max(length(retrieval_bigrams(query)), 1L)
  bigram_ratio <- bigram_hits / bigram_total
  coverage <- sum(c(title_stats$token_hits, summary_stats$token_hits, preview_stats$token_hits) > 0) / 3
  workflow_stats <- compute_retrieval_match_stats(workflow_text, query)
  accessor_stats <- compute_retrieval_match_stats(accessor_text, query)
  workflow_ratio <- workflow_stats$token_hits / workflow_stats$token_total
  accessor_ratio <- accessor_stats$token_hits / accessor_stats$token_total
  query_signals <- detect_query_task_signals(query)
  task_alignment <- task_signal_alignment(candidate$task_tags %||% character(0), query_signals)

  match_component <- policy$token_match_weight * token_ratio
  exact_component <- if (isTRUE(stats$exact_query)) policy$exact_query_bonus else 0
  title_component <- policy$title_match_weight * title_ratio
  summary_component <- policy$summary_match_weight * summary_ratio
  preview_component <- policy$preview_match_weight * preview_ratio
  bigram_component <- policy$bigram_match_weight * bigram_ratio
  coverage_component <- policy$coverage_weight * coverage
  workflow_component <- policy$workflow_hint_weight * workflow_ratio
  accessor_component <- policy$accessor_match_weight * accessor_ratio
  semantic_component <- if (identical(provider, "semantic_objects")) policy$semantic_object_bonus else 0
  task_signal_component <- policy$task_signal_weight * task_alignment
  source_component <- policy$source_kind_bonus[[provider]] %||% 0

  recency_component <- 0
  ts <- parse_retrieval_timestamp(candidate$timestamp %||% candidate$created_at %||% candidate$updated_at %||% "")
  if (!is.na(ts)) {
    age_days <- max(as.numeric(difftime(Sys.time(), ts, units = "days")), 0)
    freshness <- max(0, 1 - min(age_days, 30) / 30)
    recency_component <- policy$recency_weight * freshness
  }

  candidate$score <- as.numeric(
    provider_weight +
      match_component +
      exact_component +
      title_component +
      summary_component +
      preview_component +
      bigram_component +
      coverage_component +
      workflow_component +
      accessor_component +
      semantic_component +
      task_signal_component +
      source_component +
      recency_component
  )
  candidate$provider_rank <- as.integer(provider_rank)
  candidate$token_hits <- stats$token_hits
  candidate$token_total <- stats$token_total
  candidate$exact_query <- isTRUE(stats$exact_query)
  candidate$bigram_hits <- as.integer(bigram_hits)
  candidate$coverage <- coverage
  candidate$workflow_hits <- workflow_stats$token_hits
  candidate$accessor_hits <- accessor_stats$token_hits
  candidate$task_alignment <- task_alignment
  candidate
}

#' @keywords internal
rank_retrieval_hits <- function(retrieval_cache, query, cfg) {
  retrieval_cache <- retrieval_cache %||% list()
  order_vec <- retrieval_cache$provider_order %||% default_retrieval_provider_names()
  rank_map <- stats::setNames(seq_along(order_vec), order_vec)

  providers <- list(
    project_memory_snippets = retrieval_cache$snippets %||% list(),
    project_memory_fixes = retrieval_cache$fixes %||% list(),
    semantic_objects = retrieval_cache$semantic_objects %||% list(),
    task_state = retrieval_cache$task_state %||% list(),
    session_memory = retrieval_cache$session_memory %||% list(),
    documents = retrieval_cache$documents %||% list(),
    transcript_segments = retrieval_cache$transcript_segments %||% list(),
    execution_monitor = retrieval_cache$execution_monitor %||% list(),
    system_info = retrieval_cache$system_info %||% list(),
    runtime_state = retrieval_cache$runtime_state %||% list()
  )

  hits <- list()
  for (provider_name in names(providers)) {
    entries <- providers[[provider_name]]
    if (length(entries) == 0) {
      next
    }
    for (entry in entries) {
      candidate <- list(
        retrieval_id = sprintf("%s-%02d", provider_name, length(hits) + 1L),
        provider = provider_name,
        title = entry$title %||% entry$file_name %||% entry$key %||% entry$summary %||% provider_name,
        summary = entry$summary %||% entry$description %||% "",
        preview = entry$preview %||% "",
        timestamp = entry$timestamp %||% entry$created_at %||% entry$updated_at %||% "",
        workflow_steps = entry$workflow_steps %||% character(0),
        accessors = entry$accessors %||% character(0),
        task_tags = entry$task_tags %||% character(0)
      )
      hits[[length(hits) + 1L]] <- score_retrieval_candidate(
        candidate,
        query = query,
        cfg = cfg,
        provider_rank = rank_map[[provider_name]] %||% 999L
      )
    }
  }

  if (length(hits) == 0) {
    return(list())
  }

  scores <- vapply(hits, function(hit) hit$score %||% 0, numeric(1))
  ranks <- vapply(hits, function(hit) hit$provider_rank %||% 999L, integer(1))
  token_hits <- vapply(hits, function(hit) hit$token_hits %||% 0L, integer(1))
  bigram_hits <- vapply(hits, function(hit) hit$bigram_hits %||% 0L, integer(1))
  coverage <- vapply(hits, function(hit) hit$coverage %||% 0, numeric(1))
  ordered <- order(scores, coverage, token_hits, bigram_hits, -ranks, decreasing = TRUE)
  hits <- hits[ordered]

  max_total <- cfg$retrieval_scoring_policy$max_total_results %||% 6L
  hits[seq_len(min(length(hits), max_total))]
}

#' @keywords internal
learned_rerank_retrieval_hits <- function(hits, query, session = NULL, regime = "green") {
  if (length(hits) < 2 || !retrieval_reranking_enabled(session)) {
    return(hits)
  }

  model_ref <- resolve_retrieval_reranking_model(session)
  if (is.null(model_ref)) {
    return(hits)
  }

  policy <- resolve_retrieval_reranking_policy(session)
  current_regime <- regime %||% "green"
  if (identical(current_regime, "unknown")) {
    current_regime <- "green"
  }
  if (context_regime_rank(current_regime) < context_regime_rank(policy$min_regime)) {
    return(hits)
  }

  top_n <- min(length(hits), policy$top_n %||% 4L)
  rerank_hits <- hits[seq_len(top_n)]
  remainder <- if (length(hits) > top_n) hits[(top_n + 1L):length(hits)] else list()

  schema <- z_object(
    ordered_ids = z_array(z_string("Candidate retrieval_id in preferred order"))
  )
  prompt_lines <- c(
    "Rerank the retrieval candidates by which ones should be shown first to the agent.",
    "Prefer items that are most relevant to the query and most useful for the immediate task.",
    sprintf("Query: %s", query),
    "",
    "Candidates:"
  )
  prompt_lines <- c(prompt_lines, vapply(rerank_hits, function(hit) {
    sprintf(
      "- id=%s | provider=%s | deterministic_score=%.2f | title=%s | summary=%s | preview=%s",
      hit$retrieval_id %||% "",
      hit$provider %||% "",
      hit$score %||% 0,
      trim_context_preview(hit$title %||% "", max_chars = 80L),
      trim_context_preview(hit$summary %||% "", max_chars = 120L),
      trim_context_preview(hit$preview %||% "", max_chars = 120L)
    )
  }, character(1)))

  result <- tryCatch(
    generate_object(
      model = model_ref,
      prompt = paste(prompt_lines, collapse = "\n"),
      schema = schema,
      schema_name = "retrieval_rerank",
      temperature = policy$temperature %||% 0
    ),
    error = function(e) NULL
  )
  ordered_ids <- result$object$ordered_ids %||% character(0)
  ordered_ids <- as.character(ordered_ids)
  ordered_ids <- ordered_ids[ordered_ids %in% vapply(rerank_hits, function(hit) hit$retrieval_id %||% "", character(1))]
  if (length(ordered_ids) == 0) {
    return(hits)
  }

  by_id <- stats::setNames(rerank_hits, vapply(rerank_hits, function(hit) hit$retrieval_id %||% "", character(1)))
  reranked <- unname(by_id[ordered_ids])
  remaining_ids <- setdiff(names(by_id), ordered_ids)
  if (length(remaining_ids) > 0) {
    reranked <- c(reranked, unname(by_id[remaining_ids]))
  }
  reranked <- c(reranked, remainder)

  for (i in seq_along(reranked)) {
    reranked[[i]]$reranked <- TRUE
    reranked[[i]]$rerank_position <- i
  }
  reranked
}

#' @keywords internal
render_retrieval_value_preview <- function(value, max_chars = 180L) {
  if (is.null(value)) {
    return("")
  }
  if (is.character(value)) {
    return(trim_context_preview(paste(value, collapse = " "), max_chars = max_chars))
  }
  if (is.atomic(value)) {
    return(trim_context_preview(paste(as.character(utils::head(value, 10L)), collapse = ", "), max_chars = max_chars))
  }
  if (is.data.frame(value)) {
    preview <- paste(utils::capture.output(print(utils::head(value, 3L))), collapse = " ")
    return(trim_context_preview(preview, max_chars = max_chars))
  }
  if (is.list(value)) {
    preview <- tryCatch(safe_to_json(value, auto_unbox = TRUE), error = function(e) {
      paste(capture.output(str(value, max.level = 1, list.len = 5)), collapse = " ")
    })
    return(trim_context_preview(preview, max_chars = max_chars))
  }
  trim_context_preview(as.character(value), max_chars = max_chars)
}

#' @keywords internal
build_session_memory_retrieval <- function(session, query, limit = 3L, min_hits = 1L) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    return(list())
  }

  keys <- session$list_memory() %||% character(0)
  if (length(keys) == 0 || !nzchar(query)) {
    return(list())
  }

  matches <- list()
  for (key in keys) {
    value <- session$get_memory(key)
    preview <- render_retrieval_value_preview(value)
    haystack <- paste(key, preview, collapse = " ")
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits)) {
      next
    }
    matches[[length(matches) + 1L]] <- list(
      key = key,
      summary = sprintf("Memory `%s`", key),
      preview = preview
    )
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_document_retrieval <- function(session, query, limit = 2L, min_hits = 1L) {
  if (is.null(session) || !inherits(session, "ChatSession") || !nzchar(query)) {
    return(list())
  }

  documents <- session$get_metadata("channel_documents", default = list()) %||% list()
  if (length(documents) == 0) {
    return(list())
  }

  matches <- list()
  for (doc in rev(documents)) {
    summary <- doc$summary %||% ""
    chunks <- unlist(doc$chunks %||% list(), use.names = FALSE)
    matched_chunk <- ""
    if (!retrieval_text_matches(summary, query, min_hits = min_hits) && length(chunks) > 0) {
      for (chunk in chunks) {
        if (retrieval_text_matches(chunk, query, min_hits = min_hits)) {
          matched_chunk <- chunk
          break
        }
      }
      if (!nzchar(matched_chunk)) {
        next
      }
    }
    matches[[length(matches) + 1L]] <- list(
      file_name = doc$file_name %||% "document",
      summary = trim_context_preview(summary %||% matched_chunk, max_chars = 160L),
      preview = if (nzchar(matched_chunk)) trim_context_preview(matched_chunk, max_chars = 180L) else ""
    )
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_transcript_segment_retrieval <- function(state, query, limit = 2L, min_hits = 1L) {
  state <- normalize_context_state(state)
  segments <- state$transcript_segments %||% list()
  if (length(segments) == 0 || !nzchar(query)) {
    return(list())
  }

  matches <- list()
  for (segment in rev(segments)) {
    summary <- segment$summary %||% ""
    detail <- segment$detail %||% ""
    searchable <- paste(c(summary, detail), collapse = "\n")
    if (!retrieval_text_matches(searchable, query, min_hits = min_hits)) {
      next
    }
    preview_src <- if (nzchar(detail)) detail else summary
    matches[[length(matches) + 1L]] <- list(
      summary = trim_context_preview(summary, max_chars = 240L),
      preview = trim_context_preview(preview_src, max_chars = 400L)
    )
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_semantic_object_retrieval <- function(state, query, limit = 3L, min_hits = 1L) {
  state <- normalize_context_state(state)
  cards <- state$object_cards %||% list()
  if (length(cards) == 0 || !nzchar(query)) {
    return(list())
  }

  matches <- list()
  for (card in unname(cards)) {
    workflow_steps <- card$workflow_hint$steps %||% character(0)
    accessors <- card$accessors %||% character(0)
    inspection_lines <- unlist(card$inspection_hint %||% list(), use.names = FALSE)
    haystack <- paste(
      card$name %||% "",
      paste(card$class %||% character(0), collapse = " "),
      card$adapter %||% "",
      card$summary %||% "",
      paste(workflow_steps, collapse = " "),
      paste(accessors, collapse = " "),
      paste(inspection_lines, collapse = " "),
      collapse = " "
    )
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits)) {
      next
    }

    matches[[length(matches) + 1L]] <- list(
      key = card$name %||% "",
      summary = card$summary %||% "",
      preview = paste(c(
        if (length(workflow_steps) > 0) paste("workflow:", paste(utils::head(workflow_steps, 3L), collapse = " -> ")) else NULL,
        if (length(accessors) > 0) paste("accessors:", paste(utils::head(accessors, 4L), collapse = ", ")) else NULL
      ), collapse = " | "),
      workflow_steps = workflow_steps,
      accessors = accessors,
      adapter = card$adapter %||% "",
      kind = card$kind %||% "object",
      title = card$name %||% ""
    )
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_task_state_retrieval <- function(state, query, limit = 4L, min_hits = 0L) {
  state <- normalize_context_state(state)
  if (!nzchar(query)) {
    return(list())
  }

  candidates <- list()

  for (item in state$active_facts %||% list()) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Active fact",
      summary = item$text %||% "",
      preview = "",
      task_tags = c("fact", "state", "context"),
      category = "active_fact"
    )
  }

  for (item in state$decisions %||% list()) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Decision",
      summary = item$text %||% "",
      preview = "",
      task_tags = c("decision", "plan", "state"),
      category = "decision"
    )
  }

  for (item in state$open_loops %||% list()) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Open loop",
      summary = item$text %||% "",
      preview = "",
      task_tags = c("next", "todo", "state", if (identical(item$source %||% "", "tool_error")) c("debug", "error", "runtime") else character(0)),
      category = "open_loop"
    )
  }

  carryover <- state$carryover %||% list()
  if (!is.null(carryover$current_agent) || length(carryover$stack %||% list()) > 0) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Carryover state",
      summary = trim_context_preview(paste(
        carryover$current_agent %||% "",
        carryover$global_task %||% "",
        paste(vapply(carryover$stack %||% list(), function(item) item$task %||% "", character(1)), collapse = " ")
      ), max_chars = 180L),
      preview = "",
      task_tags = c("task", "state", "context", "runtime"),
      category = "carryover"
    )
  }

  for (item in state$tool_digest %||% list()) {
    candidates[[length(candidates) + 1L]] <- list(
      title = sprintf("Tool %s", item$tool %||% "tool"),
      summary = item$summary %||% "",
      preview = "",
      task_tags = c("tool", "runtime", if (identical(item$status %||% "", "error")) c("debug", "error") else character(0)),
      category = "tool_digest",
      timestamp = item$timestamp %||% ""
    )
  }

  for (item in state$artifact_cards %||% list()) {
    candidates[[length(candidates) + 1L]] <- list(
      title = basename(item$path %||% ""),
      summary = item$summary %||% "",
      preview = "",
      task_tags = c("artifact", "output", "file", "state"),
      category = "artifact",
      timestamp = item$timestamp %||% ""
    )
  }

  matches <- list()
  query_signals <- detect_query_task_signals(query)
  for (candidate in candidates) {
    haystack <- paste(candidate$title %||% "", candidate$summary %||% "", collapse = " ")
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits) &&
        task_signal_alignment(candidate$task_tags %||% character(0), query_signals) <= 0) {
      next
    }
    matches[[length(matches) + 1L]] <- candidate
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_execution_monitor_retrieval <- function(state, query, limit = 3L, min_hits = 1L) {
  state <- normalize_context_state(state)
  execution_log <- state$execution_log %||% list()
  if (length(execution_log) == 0 || !nzchar(query)) {
    return(list())
  }

  matches <- list()
  for (entry in rev(execution_log)) {
    haystack <- paste(
      entry$command %||% "",
      entry$result %||% "",
      entry$error %||% "",
      entry$warning %||% "",
      collapse = " "
    )
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits)) {
      next
    }

    matches[[length(matches) + 1L]] <- list(
      title = sprintf("Execution: %s", trim_context_preview(entry$command %||% "command", max_chars = 60L)),
      summary = if (!is.null(entry$error) && nzchar(entry$error %||% "")) {
        sprintf("Error: %s", trim_context_preview(entry$error, max_chars = 140L))
      } else if (!is.null(entry$warning) && nzchar(entry$warning %||% "")) {
        sprintf("Warning: %s", trim_context_preview(entry$warning, max_chars = 140L))
      } else {
        trim_context_preview(entry$result %||% "success", max_chars = 160L)
      },
      preview = paste(c(
        if (!is.null(entry$timing)) sprintf("timing: %.2fs", entry$timing) else NULL,
        if (!is.null(entry$memory_mb)) sprintf("memory: %.1fMB", entry$memory_mb) else NULL,
        if (!is.null(entry$exit_code)) sprintf("exit: %d", entry$exit_code) else NULL
      ), collapse = " | "),
      task_tags = c(
        "execution", "runtime",
        if (!is.null(entry$error) && nzchar(entry$error %||% "")) c("error", "debug") else character(0),
        if (!is.null(entry$warning) && nzchar(entry$warning %||% "")) "warning" else character(0)
      ),
      timestamp = entry$timestamp %||% ""
    )
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_system_info_retrieval <- function(state, query, limit = 2L, min_hits = 1L) {
  state <- normalize_context_state(state)
  system_info <- state$system_info %||% list()
  if (length(system_info) == 0 || !nzchar(query)) {
    return(list())
  }

  candidates <- list()

  if (!is.null(system_info$os)) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Operating System",
      summary = sprintf("%s %s", system_info$os$type %||% "", system_info$os$version %||% ""),
      preview = paste(c(
        if (!is.null(system_info$os$platform)) sprintf("platform: %s", system_info$os$platform) else NULL,
        if (!is.null(system_info$os$arch)) sprintf("arch: %s", system_info$os$arch) else NULL
      ), collapse = " | "),
      task_tags = c("system", "os", "environment")
    )
  }

  if (!is.null(system_info$r_version)) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "R Version",
      summary = sprintf("R %s", system_info$r_version %||% ""),
      preview = if (!is.null(system_info$r_platform)) sprintf("platform: %s", system_info$r_platform) else "",
      task_tags = c("r", "version", "runtime")
    )
  }

  if (!is.null(system_info$memory)) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Memory",
      summary = sprintf("Total: %.1fGB, Available: %.1fGB",
                       (system_info$memory$total_mb %||% 0) / 1024,
                       (system_info$memory$available_mb %||% 0) / 1024),
      preview = if (!is.null(system_info$memory$used_percent)) {
        sprintf("used: %.1f%%", system_info$memory$used_percent)
      } else {
        ""
      },
      task_tags = c("memory", "system", "performance")
    )
  }

  if (!is.null(system_info$cpu)) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "CPU",
      summary = sprintf("%d cores", system_info$cpu$cores %||% 0),
      preview = if (!is.null(system_info$cpu$model)) {
        trim_context_preview(system_info$cpu$model, max_chars = 80L)
      } else {
        ""
      },
      task_tags = c("cpu", "system", "performance")
    )
  }

  if (!is.null(system_info$working_dir)) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Working Directory",
      summary = system_info$working_dir,
      preview = "",
      task_tags = c("directory", "environment", "path")
    )
  }

  matches <- list()
  for (candidate in candidates) {
    haystack <- paste(candidate$title %||% "", candidate$summary %||% "", candidate$preview %||% "", collapse = " ")
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits)) {
      next
    }
    matches[[length(matches) + 1L]] <- candidate
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
build_runtime_state_retrieval <- function(state, query, limit = 3L, min_hits = 1L) {
  state <- normalize_context_state(state)
  runtime_state <- state$runtime_state %||% list()
  if (length(runtime_state) == 0 || !nzchar(query)) {
    return(list())
  }

  candidates <- list()

  if (!is.null(runtime_state$connections) && length(runtime_state$connections) > 0) {
    for (conn in runtime_state$connections) {
      candidates[[length(candidates) + 1L]] <- list(
        title = sprintf("Connection: %s", conn$description %||% "unknown"),
        summary = sprintf("Type: %s, Status: %s", conn$class %||% "connection", conn$status %||% "open"),
        preview = if (!is.null(conn$mode)) sprintf("mode: %s", conn$mode) else "",
        task_tags = c("connection", "runtime", "io")
      )
    }
  }

  if (!is.null(runtime_state$graphics_devices) && length(runtime_state$graphics_devices) > 0) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Graphics Devices",
      summary = sprintf("%d active device(s)", length(runtime_state$graphics_devices)),
      preview = paste(vapply(runtime_state$graphics_devices, function(d) d$name %||% "device", character(1)), collapse = ", "),
      task_tags = c("graphics", "device", "runtime")
    )
  }

  if (!is.null(runtime_state$options) && length(runtime_state$options) > 0) {
    key_options <- c("width", "digits", "scipen", "stringsAsFactors", "warn", "error")
    relevant_opts <- runtime_state$options[names(runtime_state$options) %in% key_options]
    if (length(relevant_opts) > 0) {
      candidates[[length(candidates) + 1L]] <- list(
        title = "R Options",
        summary = paste(vapply(names(relevant_opts), function(n) {
          sprintf("%s=%s", n, as.character(relevant_opts[[n]]))
        }, character(1)), collapse = ", "),
        preview = "",
        task_tags = c("options", "settings", "runtime")
      )
    }
  }

  if (!is.null(runtime_state$search_path) && length(runtime_state$search_path) > 0) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Search Path",
      summary = sprintf("%d entries", length(runtime_state$search_path)),
      preview = paste(utils::head(runtime_state$search_path, 5L), collapse = ", "),
      task_tags = c("search", "path", "runtime", "packages")
    )
  }

  if (!is.null(runtime_state$loaded_packages) && length(runtime_state$loaded_packages) > 0) {
    candidates[[length(candidates) + 1L]] <- list(
      title = "Loaded Packages",
      summary = sprintf("%d package(s) loaded", length(runtime_state$loaded_packages)),
      preview = paste(utils::head(runtime_state$loaded_packages, 8L), collapse = ", "),
      task_tags = c("packages", "runtime", "environment")
    )
  }

  if (!is.null(runtime_state$env_vars) && length(runtime_state$env_vars) > 0) {
    key_vars <- c("PATH", "HOME", "R_LIBS", "R_LIBS_USER", "TMPDIR", "LANG")
    relevant_vars <- runtime_state$env_vars[names(runtime_state$env_vars) %in% key_vars]
    if (length(relevant_vars) > 0) {
      candidates[[length(candidates) + 1L]] <- list(
        title = "Environment Variables",
        summary = sprintf("%d key variable(s)", length(relevant_vars)),
        preview = paste(vapply(names(relevant_vars), function(n) {
          sprintf("%s=%s", n, trim_context_preview(relevant_vars[[n]], max_chars = 40L))
        }, character(1)), collapse = " | "),
        task_tags = c("environment", "variables", "system")
      )
    }
  }

  matches <- list()
  for (candidate in candidates) {
    haystack <- paste(candidate$title %||% "", candidate$summary %||% "", candidate$preview %||% "", collapse = " ")
    if (!retrieval_text_matches(haystack, query, min_hits = min_hits)) {
      next
    }
    matches[[length(matches) + 1L]] <- candidate
    if (length(matches) >= limit) {
      break
    }
  }

  matches
}

#' @keywords internal
extract_tool_recovery_input <- function(arguments = list()) {
  arguments <- arguments %||% list()
  for (field in c("code", "command", "path", "name")) {
    value <- arguments[[field]] %||% NULL
    if (is.character(value) && length(value) == 1 && nzchar(trimws(value))) {
      return(trimws(value))
    }
  }
  ""
}

#' @keywords internal
record_project_memory_recoveries <- function(session, generation_result = NULL) {
  if (is.null(generation_result) ||
      !requireNamespace("DBI", quietly = TRUE) ||
      !requireNamespace("RSQLite", quietly = TRUE)) {
    return(0L)
  }

  project_root <- resolve_project_memory_root(session)
  if (is.null(project_root) || !dir.exists(project_root)) {
    return(0L)
  }

  memory <- tryCatch(project_memory(project_root = project_root), error = function(e) NULL)
  if (is.null(memory)) {
    return(0L)
  }

  tool_calls <- generation_result$all_tool_calls %||% list()
  tool_results <- generation_result$all_tool_results %||% list()
  if (length(tool_calls) == 0 || length(tool_results) == 0) {
    return(0L)
  }

  calls_by_id <- setNames(tool_calls, vapply(tool_calls, function(tc) tc$id %||% "", character(1)))
  last_errors <- list()
  stored <- 0L
  recoverable_tools <- c("execute_r_code", "execute_r_code_local", "bash")

  for (tool_result in tool_results) {
    if (!(tool_result$name %in% recoverable_tools)) {
      next
    }
    tool_call <- calls_by_id[[tool_result$id %||% ""]]
    if (is.null(tool_call)) {
      next
    }
    input_text <- extract_tool_recovery_input(tool_call$arguments)
    if (!nzchar(input_text)) {
      next
    }

    if (isTRUE(tool_result$is_error)) {
      last_errors[[tool_result$name]] <- list(
        input = input_text,
        error = tool_result$result %||% "Tool execution error"
      )
      next
    }

    prior_error <- last_errors[[tool_result$name]] %||% NULL
    if (is.null(prior_error)) {
      next
    }
    if (identical(trimws(prior_error$input %||% ""), trimws(input_text))) {
      next
    }

    tryCatch(
      memory$store_fix(
        original_code = prior_error$input,
        error = prior_error$error %||% "Tool execution error",
        fixed_code = input_text,
        fix_description = sprintf("Recovered `%s` after a previous tool error during adaptive context execution.", tool_result$name)
      ),
      error = function(e) NULL
    )
    stored <- stored + 1L
    last_errors[[tool_result$name]] <- NULL
  }

  stored
}

#' @keywords internal
build_project_memory_fix_retrieval <- function(session, state = NULL, limit = 2L) {
  if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("RSQLite", quietly = TRUE)) {
    return(list())
  }

  project_root <- resolve_project_memory_root(session)
  if (is.null(project_root) || !dir.exists(project_root)) {
    return(list())
  }

  memory <- tryCatch(project_memory(project_root = project_root), error = function(e) NULL)
  if (is.null(memory)) {
    return(list())
  }

  state <- normalize_context_state(state)
  tool_errors <- Filter(function(item) identical(item$source %||% "", "tool_error"), state$open_loops %||% list())
  if (length(tool_errors) == 0) {
    return(list())
  }

  fixes <- list()
  for (item in tool_errors) {
    error_query <- sub("^Resolve tool error in `[^`]+`:\\s*", "", item$text %||% "", perl = TRUE)
    similar <- tryCatch(memory$find_similar_fix(error_query), error = function(e) NULL)
    if (is.null(similar) || length(similar) == 0) {
      next
    }
    fixes[[length(fixes) + 1L]] <- list(
      error = trim_context_preview(similar$error_message %||% similar$error %||% "", max_chars = 160L),
      fix = trim_context_preview(similar$fixed_code %||% "", max_chars = 180L),
      description = trim_context_preview(similar$fix_description %||% "Known fix", max_chars = 160L),
      created_at = similar$created_at %||% ""
    )
    if (length(fixes) >= limit) {
      break
    }
  }

  fixes
}

#' @keywords internal
build_project_memory_retrieval <- function(session, messages = NULL, state = NULL, limit = 3L) {
  cfg <- get_retrieval_runtime_config(session)
  providers <- cfg$retrieval_providers %||% list()
  provider_order <- cfg$retrieval_provider_order %||% default_retrieval_provider_names()
  limits <- cfg$retrieval_provider_limits %||% default_retrieval_provider_limits()
  min_hits <- cfg$retrieval_min_hits %||% default_retrieval_min_hits()

  query <- build_project_memory_query(messages = messages, state = state)
  snippets <- list()
  matched_query <- query
  project_root <- resolve_project_memory_root(session)
  project_memory_snippets_enabled <- isTRUE(providers$project_memory_snippets)
  project_memory_fixes_enabled <- isTRUE(providers$project_memory_fixes)
  project_memory_available <- nzchar(query) &&
    requireNamespace("DBI", quietly = TRUE) &&
    requireNamespace("RSQLite", quietly = TRUE) &&
    !is.null(project_root) &&
    dir.exists(project_root)

  if (isTRUE(project_memory_available) && isTRUE(project_memory_snippets_enabled)) {
    memory <- tryCatch(project_memory(project_root = project_root), error = function(e) NULL)
    if (!is.null(memory)) {
      query_variants <- unique(c(
        query,
        strsplit(query, "\\s+")[[1]][1],
        paste(utils::head(strsplit(query, "\\s+")[[1]], 2L), collapse = " ")
      ))
      query_variants <- query_variants[nzchar(query_variants)]

      hits <- NULL
      for (variant in query_variants) {
        hits <- tryCatch(memory$search_snippets(variant, limit = limits$project_memory_snippets %||% limit), error = function(e) NULL)
        if (!is.null(hits) && is.data.frame(hits) && nrow(hits) > 0) {
          matched_query <- variant
          break
        }
      }
      if (!is.null(hits) && is.data.frame(hits) && nrow(hits) > 0) {
        snippets <- lapply(seq_len(nrow(hits)), function(i) {
          row <- hits[i, , drop = FALSE]
          list(
            summary = trim_context_preview(row$description[[1]] %||% row$context[[1]] %||% "memory hit", max_chars = 160L),
            preview = trim_context_preview(row$code[[1]] %||% "", max_chars = 180L),
            tags = row$tags[[1]] %||% "",
            created_at = row$created_at[[1]] %||% ""
          )
        })
      }
    }
  }

  fixes <- if (isTRUE(project_memory_available) && isTRUE(project_memory_fixes_enabled)) {
    build_project_memory_fix_retrieval(session, state = state, limit = limits$project_memory_fixes %||% 2L)
  } else {
    list()
  }
  semantic_objects <- if (isTRUE(providers$semantic_objects)) {
    build_semantic_object_retrieval(
      state,
      query,
      limit = limits$semantic_objects %||% 3L,
      min_hits = min_hits$semantic_objects %||% 1L
    )
  } else {
    list()
  }
  task_state <- if (isTRUE(providers$task_state)) {
    build_task_state_retrieval(
      state,
      query,
      limit = limits$task_state %||% 4L,
      min_hits = min_hits$task_state %||% 0L
    )
  } else {
    list()
  }
  session_memory <- if (isTRUE(providers$session_memory)) {
    build_session_memory_retrieval(
      session,
      query,
      limit = limits$session_memory %||% 3L,
      min_hits = min_hits$session_memory %||% 1L
    )
  } else {
    list()
  }
  documents <- if (isTRUE(providers$documents)) {
    build_document_retrieval(
      session,
      query,
      limit = limits$documents %||% 2L,
      min_hits = min_hits$documents %||% 1L
    )
  } else {
    list()
  }
  transcript_segments <- if (isTRUE(providers$transcript_segments)) {
    build_transcript_segment_retrieval(
      state,
      query,
      limit = limits$transcript_segments %||% 2L,
      min_hits = min_hits$transcript_segments %||% 1L
    )
  } else {
    list()
  }
  execution_monitor <- if (isTRUE(providers$execution_monitor)) {
    build_execution_monitor_retrieval(
      state,
      query,
      limit = limits$execution_monitor %||% 3L,
      min_hits = min_hits$execution_monitor %||% 1L
    )
  } else {
    list()
  }
  system_info <- if (isTRUE(providers$system_info)) {
    build_system_info_retrieval(
      state,
      query,
      limit = limits$system_info %||% 2L,
      min_hits = min_hits$system_info %||% 1L
    )
  } else {
    list()
  }
  runtime_state <- if (isTRUE(providers$runtime_state)) {
    build_runtime_state_retrieval(
      state,
      query,
      limit = limits$runtime_state %||% 3L,
      min_hits = min_hits$runtime_state %||% 1L
    )
  } else {
    list()
  }
  if (length(snippets) == 0 &&
      length(fixes) == 0 &&
      length(semantic_objects) == 0 &&
      length(task_state) == 0 &&
      length(session_memory) == 0 &&
      length(documents) == 0 &&
      length(transcript_segments) == 0 &&
      length(execution_monitor) == 0 &&
      length(system_info) == 0 &&
      length(runtime_state) == 0) {
    return(list())
  }

  retrieval_cache <- list(
    query = if (length(snippets) > 0) matched_query else query,
    project_root = project_root %||% "",
    snippets = snippets,
    fixes = fixes,
    semantic_objects = semantic_objects,
    task_state = task_state,
    session_memory = session_memory,
    documents = documents,
    transcript_segments = transcript_segments,
    execution_monitor = execution_monitor,
    system_info = system_info,
    runtime_state = runtime_state,
    provider_order = provider_order
  )
  retrieval_cache$ranked_hits <- rank_retrieval_hits(retrieval_cache, retrieval_cache$query %||% query, cfg)
  retrieval_cache$ranked_hits <- learned_rerank_retrieval_hits(
    retrieval_cache$ranked_hits,
    query = retrieval_cache$query %||% query,
    session = session,
    regime = session$get_context_state()$occupancy$status %||% "green"
  )

  retrieval_cache
}

#' @keywords internal
get_session_context_metrics <- function(session,
                                        model_ref = NULL,
                                        system_prompt = NULL,
                                        messages = NULL) {
  model_ref <- model_ref %||% tryCatch(session$get_model_id(), error = function(e) NULL)
  if (is.null(model_ref) || !nzchar(model_ref)) {
    return(NULL)
  }

  sep_pos <- regexpr(":", model_ref, fixed = TRUE)[1]
  if (sep_pos <= 1) {
    return(NULL)
  }

  provider <- substr(model_ref, 1L, sep_pos - 1L)
  model_id <- substr(model_ref, sep_pos + 1L, nchar(model_ref))
  info <- tryCatch(resolve_known_model_info(provider, model_id), error = function(e) NULL)

  override_window <- if (!is.null(session) && inherits(session, "ChatSession")) {
    session$get_metadata("context_window_override", default = NULL)
  } else {
    NULL
  }
  override_max_output <- if (!is.null(session) && inherits(session, "ChatSession")) {
    session$get_metadata("max_output_tokens_override", default = NULL)
  } else {
    NULL
  }

  context_window <- override_window %||% info$context$context_window %||% infer_session_context_window(provider, model_id)
  max_output <- override_max_output %||% info$context$max_output_tokens %||% NA_integer_
  calibration <- get_token_calibration_factor(session, model_ref)
  raw_used_tokens <- estimate_prompt_tokens(
    messages = messages %||% tryCatch(session$get_history(), error = function(e) list()),
    system = system_prompt %||% tryCatch(session$as_list()$system_prompt %||% "", error = function(e) "")
  )
  used_tokens <- ceiling(raw_used_tokens * calibration)
  remaining_tokens <- if (!is.na(context_window) && !is.na(used_tokens)) {
    max(context_window - used_tokens, 0)
  } else {
    NA_real_
  }
  ratio <- if (!is.na(context_window) && !is.na(used_tokens) && context_window > 0) {
    used_tokens / context_window
  } else {
    NA_real_
  }
  regime <- classify_context_regime(ratio)
  is_estimated <- !is.null(override_window) || is.null(info) || is.null(info$context$context_window)

  list(
    provider = provider,
    model_id = model_id,
    context_window = context_window,
    max_output = max_output,
    used_tokens = used_tokens,
    remaining_tokens = remaining_tokens,
    ratio = ratio,
    regime = regime,
    estimated = is_estimated
  )
}

#' @keywords internal
assemble_session_messages <- function(session,
                                      messages = NULL,
                                      system = NULL,
                                      persist = TRUE,
                                      allow_llm_compaction = TRUE) {
  if (is.null(session) || !inherits(session, "ChatSession")) {
    rlang::abort("assemble_session_messages() requires a ChatSession.")
  }

  messages <- messages %||% session$get_history()
  mode <- get_session_context_management_mode(session)
  metrics <- get_session_context_metrics(
    session = session,
    system_prompt = system,
    messages = messages
  )

  state <- normalize_context_state(session$get_metadata("context_state", default = NULL))
  if (!is.null(metrics)) {
    state$occupancy <- list(
      estimated_prompt_tokens = metrics$used_tokens %||% NA_real_,
      context_window = metrics$context_window %||% NA_real_,
      ratio = metrics$ratio %||% NA_real_,
      status = metrics$regime %||% "unknown"
    )
  }

  assembled_messages <- messages
  summary_block <- ""
  compaction_records <- list()

  if (!length(messages)) {
    state$rolling_summary <- ""
    state$compacted_message_count <- 0L
    state$compaction_failures <- 0L
    state$compaction_source <- NULL
    state$transcript_segments <- list()
    state$last_compaction_at <- NULL
  } else if (mode != "off") {
    recent_n <- recent_context_window_size(metrics$regime %||% "unknown")
    model_ref <- tryCatch(session$get_model_id(), error = function(e) NULL)
    calibration <- get_token_calibration_factor(session, model_ref)
    effective_input <- compute_effective_input_budget(metrics)

    # Reset stale compacted count if history was externally shrunk/rewound.
    prev_cut <- as.integer(state$compacted_message_count %||% 0L)
    if (prev_cut >= length(messages)) {
      prev_cut <- 0L
      state$compacted_message_count <- 0L
      state$rolling_summary <- ""
      state$compaction_source <- NULL
      state$transcript_segments <- list()
    }

    target_cut <- calculate_compaction_cut(
      messages = messages,
      metrics = metrics,
      recent_n = recent_n,
      calibration = calibration
    )

    llm_configured <- !is.null(getOption("aisdk.compaction_model"))
    llm_circuit_open <- (state$compaction_failures %||% 0L) >= 3L
    can_run_llm <- isTRUE(allow_llm_compaction) && llm_configured && !llm_circuit_open
    has_existing_summary <- prev_cut > 0L && nzchar(state$rolling_summary %||% "")

    if (has_existing_summary) {
      # Hysteresis gate: hold the previous compaction boundary (keeping the
      # summary block byte-identical for provider prefix cache hits) until
      # either `stride` extra messages accumulate beyond `recent_n` OR the
      # assembled prompt approaches 82% of the effective input window.
      tail_msgs <- messages[(prev_cut + 1L):length(messages)]
      stride <- getOption("aisdk.compaction_stride", 6L)
      if (!is.numeric(stride) || length(stride) != 1L || !is.finite(stride) || stride < 1) {
        stride <- 6L
      }
      stride <- as.integer(stride)
      count_trigger <- is.finite(recent_n) && length(tail_msgs) > (recent_n + stride)
      assembled_est <- ceiling(estimate_prompt_tokens(
        messages = tail_msgs,
        system = paste(c(system, state$rolling_summary), collapse = "\n\n")
      ) * calibration)
      token_trigger <- is.finite(effective_input) && assembled_est >= (effective_input * 0.82)
      need_advance <- target_cut > prev_cut && (count_trigger || token_trigger)

      # Never overwrite an existing LLM summary with a deterministic fallback
      # during post-turn refresh_context_state(allow_llm_compaction = FALSE).
      if (need_advance && !(llm_configured && !isTRUE(allow_llm_compaction))) {
        compacted_count <- target_cut
        delta_messages <- messages[(prev_cut + 1L):compacted_count]
        older_messages <- messages[seq_len(compacted_count)]
        assembled_messages <- messages[(compacted_count + 1L):length(messages)]

        state$transcript_segments <- build_compacted_transcript_segments(
          evicted_messages = delta_messages,
          start_msg_index = prev_cut + 1L,
          existing_segments = state$transcript_segments,
          regime = metrics$regime %||% "unknown"
        )
        state <- merge_evicted_working_memory(state, delta_messages)

        win <- metrics$context_window %||% NA_real_
        max_sum_chars <- if (!is.na(win) && is.finite(win) && win >= 16000) {
          min(4800L, max(1500L, as.integer(win * 0.12)))
        } else {
          1500L
        }

        used_llm <- FALSE
        if (can_run_llm) {
          use_incremental <- identical(state$compaction_source, "llm")
          llm_out <- tryCatch(
            llm_compaction_summary(
              messages = if (use_incremental) delta_messages else older_messages,
              model = getOption("aisdk.compaction_model"),
              previous_summary = if (use_incremental) state$rolling_summary else NULL,
              total_compacted = compacted_count
            ),
            error = function(e) NULL
          )
          if (!is.null(llm_out) && nzchar(llm_out)) {
            compaction_records <- attr(llm_out, "usage_records", exact = TRUE) %||% list()
            state$rolling_summary <- as.character(llm_out)
            state$compaction_source <- "llm"
            state$compaction_failures <- 0L
            used_llm <- TRUE
          } else {
            state$compaction_failures <- as.integer(state$compaction_failures %||% 0L) + 1L
          }
        }
        if (!used_llm) {
          det_out <- summarize_message_span(
            older_messages,
            max_total_chars = max_sum_chars,
            allow_llm = FALSE,
            total_compacted = compacted_count
          )
          state$rolling_summary <- as.character(det_out)
          state$compaction_source <- "deterministic"
        }

        state$compacted_message_count <- compacted_count
        state$last_compaction_at <- as.character(Sys.time())
        state <- append_context_event(
          state,
          "messages_compacted",
          list(
            compacted_message_count = as.character(compacted_count),
            delta_messages = as.character(length(delta_messages)),
            source = state$compaction_source %||% "deterministic",
            regime = metrics$regime %||% "unknown"
          )
        )
        summary_block <- state$rolling_summary %||% ""
      } else {
        assembled_messages <- tail_msgs
        summary_block <- state$rolling_summary %||% ""
      }
    } else if (target_cut > 0L) {
      # Initial compaction. Defer when called from post-turn refresh under an
      # active compaction_model so the pre-send path owns the single LLM call.
      if (llm_configured && !isTRUE(allow_llm_compaction)) {
        assembled_messages <- messages
        summary_block <- state$rolling_summary %||% ""
      } else {
        compacted_count <- target_cut
        older_messages <- messages[seq_len(compacted_count)]
        assembled_messages <- messages[(compacted_count + 1L):length(messages)]

        state$transcript_segments <- build_compacted_transcript_segments(
          evicted_messages = older_messages,
          start_msg_index = 1L,
          existing_segments = state$transcript_segments,
          regime = metrics$regime %||% "unknown"
        )
        state <- merge_evicted_working_memory(state, older_messages)

        win <- metrics$context_window %||% NA_real_
        max_sum_chars <- if (!is.na(win) && is.finite(win) && win >= 16000) {
          min(4800L, max(1500L, as.integer(win * 0.12)))
        } else {
          1500L
        }

        used_llm <- FALSE
        if (can_run_llm) {
          llm_out <- tryCatch(
            llm_compaction_summary(
              messages = older_messages,
              model = getOption("aisdk.compaction_model"),
              previous_summary = NULL,
              total_compacted = compacted_count
            ),
            error = function(e) NULL
          )
          if (!is.null(llm_out) && nzchar(llm_out)) {
            compaction_records <- attr(llm_out, "usage_records", exact = TRUE) %||% list()
            state$rolling_summary <- as.character(llm_out)
            state$compaction_source <- "llm"
            state$compaction_failures <- 0L
            used_llm <- TRUE
          } else {
            state$compaction_failures <- as.integer(state$compaction_failures %||% 0L) + 1L
          }
        }
        if (!used_llm) {
          det_out <- summarize_message_span(
            older_messages,
            max_total_chars = max_sum_chars,
            allow_llm = FALSE,
            total_compacted = compacted_count
          )
          state$rolling_summary <- as.character(det_out)
          state$compaction_source <- "deterministic"
        }

        state$compacted_message_count <- compacted_count
        state$last_compaction_at <- as.character(Sys.time())
        state <- append_context_event(
          state,
          "messages_compacted",
          list(
            compacted_message_count = as.character(compacted_count),
            source = state$compaction_source %||% "deterministic",
            regime = metrics$regime %||% "unknown"
          )
        )
        summary_block <- state$rolling_summary %||% ""
      }
    } else {
      summary_block <- state$rolling_summary %||% ""
    }
  }

  structured_block <- ""
  if (mode != "off") {
    retrieval_cache <- build_project_memory_retrieval(session, messages = messages, state = state)
    if (length(retrieval_cache) > 0) {
      retrieval_count <- length(retrieval_cache$snippets %||% list()) +
        length(retrieval_cache$fixes %||% list()) +
        length(retrieval_cache$session_memory %||% list()) +
        length(retrieval_cache$documents %||% list()) +
        length(retrieval_cache$transcript_segments %||% list())
      state$retrieval_cache <- retrieval_cache
      state <- append_context_event(
        state,
        "project_memory_retrieved",
        list(count = as.character(retrieval_count))
      )
      if (any(vapply(retrieval_cache$ranked_hits %||% list(), function(hit) isTRUE(hit$reranked), logical(1)))) {
        state <- append_context_event(
          state,
          "retrieval_reranked",
          list(count = as.character(sum(vapply(retrieval_cache$ranked_hits, function(hit) isTRUE(hit$reranked), logical(1)))))
        )
      }
    } else {
      state$retrieval_cache <- list()
    }
    if (identical(mode, "adaptive")) {
      state$context_handles <- list_context_handles(session, state = state, persist = FALSE)
    }
    structured_block <- render_context_state_block(state)
  }

  system_parts <- character(0)
  if (!is.null(system) && nzchar(system)) {
    system_parts <- c(system_parts, system)
  }
  if (nzchar(summary_block)) {
    system_parts <- c(
      system_parts,
      paste(
        "[COMPACTED CONVERSATION CONTEXT]",
        "Older transcript turns were compacted for prompt budget control.",
        summary_block,
        sep = "\n"
      )
    )
  }
  if (nzchar(structured_block)) {
    system_parts <- c(system_parts, structured_block)
  }
  assembled_system <- if (length(system_parts) > 0) paste(system_parts, collapse = "\n\n") else NULL

  # The base system prompt is the STABLE prefix; the summary/structured blocks
  # appended after it are per-turn VOLATILE. Surface the stable prefix so a
  # provider with prefix caching (Anthropic) can cache it without the volatile
  # tail busting the cache. NULL when there is no distinct stable prefix.
  stable_prefix <- if (!is.null(system) && nzchar(system)) system else NULL
  if (!is.null(stable_prefix) &&
      !is.null(assembled_system) &&
      !startsWith(assembled_system, stable_prefix)) {
    stable_prefix <- NULL # something reordered the parts; don't risk a bad split
  }

  if (isTRUE(persist)) {
    session$set_context_state(state)
  }

  list(
    messages = assembled_messages,
    system = assembled_system,
    system_cache_prefix = stable_prefix,
    metrics = metrics,
    state = state,
    compaction_records = compaction_records
  )
}
