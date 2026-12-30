#' @title Core API: High-Level Functions
#' @description
#' User-facing high-level API functions for interacting with AI models.
#' @name core_api
NULL

#' @keywords internal
parse_tool_call_json_payload <- function(payload, fallback_index = 1L) {
  payload <- trimws(payload %||% "")
  if (!nzchar(payload)) {
    return(list())
  }

  parsed <- tryCatch(
    jsonlite::parse_json(payload, simplifyVector = FALSE),
    error = function(e) {
      repaired <- repair_json_string(payload)
      tryCatch(
        jsonlite::parse_json(repaired, simplifyVector = FALSE),
        error = function(e2) NULL
      )
    }
  )

  normalize_one <- function(item, idx) {
    if (is.null(item) || !is.list(item)) {
      return(NULL)
    }

    fn <- item$`function` %||% NULL
    name <- item$name %||% item$tool_name %||% fn$name %||% ""
    if (!nzchar(name)) {
      return(NULL)
    }

    arguments <- item$arguments %||% fn$arguments %||% item$input %||% list()
    list(
      id = item$id %||% item$tool_call_id %||% sprintf("text_tool_call_%02d", idx),
      name = name,
      arguments = parse_tool_arguments(arguments, tool_name = name)
    )
  }

  normalize_many <- function(value, offset = fallback_index) {
    if (is.null(value) || !is.list(value)) {
      return(list())
    }

    if (!is.null(value$tool_calls) && is.list(value$tool_calls)) {
      return(normalize_many(value$tool_calls, offset = offset))
    }

    if (!is.null(value$name) || !is.null(value$tool_name) || !is.null(value$`function`$name)) {
      one <- normalize_one(value, offset)
      return(if (is.null(one)) list() else list(one))
    }

    calls <- list()
    for (i in seq_along(value)) {
      item <- normalize_one(value[[i]], offset + i - 1L)
      if (!is.null(item)) {
        calls[[length(calls) + 1L]] <- item
      }
    }
    calls
  }

  normalize_many(parsed, offset = fallback_index)
}

#' @keywords internal
parse_tool_call_blocks <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(list(tool_calls = NULL, text = text))
  }

  parse_tag_blocks <- function(current_text, tag, parse_block) {
    pattern <- sprintf("(?is)<%s>\\s*.*?\\s*</%s>", tag, tag)
    matches <- gregexpr(pattern, current_text, perl = TRUE)[[1]]
    if (length(matches) == 1L && identical(matches[[1]], -1L)) {
      return(list(tool_calls = list(), text = current_text))
    }

    blocks <- regmatches(current_text, list(matches))[[1]]
    calls <- list()
    for (i in seq_along(blocks)) {
      inner <- sub(sprintf("(?is)^\\s*<%s>\\s*", tag), "", blocks[[i]], perl = TRUE)
      inner <- sub(sprintf("(?is)\\s*</%s>\\s*$", tag), "", inner, perl = TRUE)
      block_calls <- parse_block(trimws(inner), length(calls) + 1L)
      if (length(block_calls) > 0) {
        calls <- c(calls, block_calls)
      }
    }

    cleaned <- current_text
    regmatches(cleaned, list(matches)) <- list(rep("", length(blocks)))
    list(tool_calls = calls, text = cleaned)
  }

  tool_calls <- list()
  cleaned_text <- text

  plural <- parse_tag_blocks(cleaned_text, "tool_calls", function(inner, fallback_index) {
    nested <- parse_tool_call_blocks(inner)
    if (!is.null(nested$tool_calls) && length(nested$tool_calls) > 0) {
      return(nested$tool_calls)
    }
    parse_tool_call_json_payload(inner, fallback_index = fallback_index)
  })
  tool_calls <- c(tool_calls, plural$tool_calls)
  cleaned_text <- plural$text

  singular <- parse_tag_blocks(cleaned_text, "tool_call", function(inner, fallback_index) {
    parse_tool_call_json_payload(inner, fallback_index = fallback_index)
  })
  tool_calls <- c(tool_calls, singular$tool_calls)
  cleaned_text <- singular$text

  cleaned_text <- gsub("(?is)<tool_calls>\\s*</tool_calls>", "", cleaned_text, perl = TRUE)
  cleaned_text <- trimws(cleaned_text)

  if (length(tool_calls) == 0) {
    return(list(tool_calls = NULL, text = text))
  }

  list(tool_calls = tool_calls, text = cleaned_text)
}

#' @keywords internal
recover_text_tool_calls <- function(result) {
  if (!is.null(result$tool_calls) && length(result$tool_calls) > 0) {
    return(result)
  }

  original_text <- result$text %||% ""
  parsed <- parse_tool_call_blocks(result$text %||% "")
  if (is.null(parsed$tool_calls) || length(parsed$tool_calls) == 0) {
    return(result)
  }

  result$tool_calls <- parsed$tool_calls
  result$text <- parsed$text
  result$text_tool_call_explicit <- TRUE
  result$text_tool_call_extra_text <- parsed$text
  result$text_tool_call_protocol_text <- original_text
  if (is.null(result$finish_reason) || !nzchar(result$finish_reason %||% "")) {
    result$finish_reason <- "tool_calls"
  }
  result
}

#' @keywords internal
parse_final_answer_block <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(list(final_answer = NULL, text = text, explicit = FALSE))
  }

  matches <- gregexpr("(?is)<final_answer>\\s*.*?\\s*</final_answer>", text, perl = TRUE)[[1]]
  if (length(matches) == 1L && identical(matches[[1]], -1L)) {
    return(list(final_answer = NULL, text = text, explicit = FALSE))
  }

  blocks <- regmatches(text, list(matches))[[1]]
  answers <- vapply(blocks, function(block) {
    inner <- sub("(?is)^\\s*<final_answer>\\s*", "", block, perl = TRUE)
    inner <- sub("(?is)\\s*</final_answer>\\s*$", "", inner, perl = TRUE)
    trimws(inner)
  }, character(1))
  answers <- answers[nzchar(answers)]

  if (length(answers) == 0) {
    return(list(final_answer = NULL, text = text, explicit = FALSE))
  }

  cleaned <- text
  regmatches(cleaned, list(matches)) <- list(rep("", length(blocks)))
  cleaned <- trimws(cleaned)

  list(
    final_answer = paste(answers, collapse = "\n\n"),
    text = cleaned,
    explicit = TRUE
  )
}

#' @keywords internal
recover_text_final_answer <- function(result) {
  original_text <- result$text %||% ""
  parsed <- parse_final_answer_block(result$text %||% "")
  result$final_answer_explicit <- isTRUE(parsed$explicit)
  result$final_answer_extra_text <- parsed$text %||% ""
  if (!isTRUE(parsed$explicit)) {
    return(result)
  }

  result$final_answer_protocol_text <- original_text
  result$text <- parsed$final_answer
  result
}

#' @keywords internal
text_tool_protocol_missing <- function(result, awaiting_protocol = FALSE) {
  if (!isTRUE(awaiting_protocol)) {
    return(FALSE)
  }

  has_tool_call <- length(result$tool_calls %||% list()) > 0
  has_final_answer <- isTRUE(result$final_answer_explicit)
  if (isTRUE(has_tool_call) && isTRUE(has_final_answer)) {
    return(TRUE)
  }
  FALSE
}

#' Create a Text-Tool-Protocol Markup Stream Filter
#'
#' Returns a stateful stream filter that strips text-based tool-protocol
#' markup (`<tool_calls>`, `<tool_call>`) from streamed model output and
#' unwraps `<final_answer>` content, so raw protocol tags never reach the
#' display. Part of the package-author extension API.
#'
#' @return An environment with a `process(text, done = FALSE)` function
#'   returning display-safe text chunks.
#' @keywords internal
#' @export
new_tool_protocol_markup_filter <- function() {
  tags <- c("tool_calls", "tool_call", "final_answer")
  start_patterns <- paste0("<", tags)
  hidden_tags <- c("tool_calls", "tool_call")
  state <- new.env(parent = emptyenv())
  state$buffer <- ""
  state$current_tag <- NULL

  keep_suffix <- function(text, n) {
    len <- nchar(text, type = "chars")
    if (len <= n) {
      text
    } else {
      substr(text, len - n + 1L, len)
    }
  }

  find_next_start <- function(buffer) {
    positions <- vapply(start_patterns, function(pattern) {
      regexpr(pattern, buffer, fixed = TRUE)[[1]]
    }, integer(1))
    valid <- which(positions > 0)
    if (length(valid) == 0) {
      return(NULL)
    }
    idx <- valid[[which.min(positions[valid])]]
    list(pos = positions[[idx]], tag = tags[[idx]], pattern = start_patterns[[idx]])
  }

  detect_open_tag <- function(buffer, tag, pattern) {
    gt_pos <- regexpr(">", buffer, fixed = TRUE)[[1]]
    if (identical(gt_pos, -1L)) {
      return(NULL)
    }

    open_text <- substr(buffer, 1L, gt_pos)
    if (!grepl(sprintf("^<%s\\s*>$", tag), open_text, perl = TRUE)) {
      return(FALSE)
    }

    list(after = gt_pos + 1L)
  }

  state$process <- function(text, done = FALSE) {
    if (!is.null(text) && nzchar(text)) {
      state$buffer <- paste0(state$buffer, text)
    }

    out <- ""

    repeat {
      if (!is.null(state$current_tag)) {
        end_tag <- paste0("</", state$current_tag, ">")
        end_pos <- regexpr(end_tag, state$buffer, fixed = TRUE)[[1]]
        if (identical(end_pos, -1L)) {
          if (state$current_tag %in% hidden_tags) {
            state$buffer <- keep_suffix(state$buffer, nchar(end_tag) - 1L)
          } else {
            keep <- nchar(end_tag) - 1L
            len <- nchar(state$buffer, type = "chars")
            if (len > keep) {
              safe_len <- len - keep
              out <- paste0(out, substr(state$buffer, 1L, safe_len))
              state$buffer <- substr(state$buffer, safe_len + 1L, len)
            }
          }
          break
        }

        if (!state$current_tag %in% hidden_tags && end_pos > 1L) {
          out <- paste0(out, substr(state$buffer, 1L, end_pos - 1L))
        }
        end_after <- end_pos + nchar(end_tag) - 1L
        state$buffer <- substr(state$buffer, end_after + 1L, nchar(state$buffer))
        state$current_tag <- NULL
        next
      }

      start <- find_next_start(state$buffer)
      if (!is.null(start)) {
        if (start$pos > 1L) {
          out <- paste0(out, substr(state$buffer, 1L, start$pos - 1L))
        }
        state$buffer <- substr(state$buffer, start$pos, nchar(state$buffer))

        open <- detect_open_tag(state$buffer, start$tag, start$pattern)
        if (is.null(open)) {
          break
        }
        if (identical(open, FALSE)) {
          out <- paste0(out, substr(state$buffer, 1L, nchar(start$pattern)))
          state$buffer <- substr(state$buffer, nchar(start$pattern) + 1L, nchar(state$buffer))
          next
        }

        state$buffer <- substr(state$buffer, open$after, nchar(state$buffer))
        state$current_tag <- start$tag
        next
      }

      if (isTRUE(done)) {
        out <- paste0(out, state$buffer)
        state$buffer <- ""
      } else {
        keep <- max(nchar(start_patterns)) - 1L
        len <- nchar(state$buffer, type = "chars")
        if (len > keep) {
          safe_len <- len - keep
          out <- paste0(out, substr(state$buffer, 1L, safe_len))
          state$buffer <- substr(state$buffer, safe_len + 1L, len)
        }
      }
      break
    }

    if (isTRUE(done)) {
      state$buffer <- ""
      state$current_tag <- NULL
    }

    out
  }

  state
}

#' @keywords internal
post_tool_protocol_tool_call_instruction <- function(use_text_tool_fallback = FALSE) {
  if (isTRUE(use_text_tool_fallback)) {
    return(paste(
      "Continue with another tool call:",
      "<tool_call>",
      "{\"name\":\"tool_name\",\"arguments\":{}}",
      "</tool_call>",
      sep = "\n"
    ))
  }

  "Continue with another tool call by using the provider's native/API tool-call interface. Do not write prose while doing so."
}

#' @keywords internal
post_tool_protocol_final_answer_instruction <- function() {
  paste(
    "Or finish the task for the user:",
    "<final_answer>",
    "Your final answer to the user.",
    "</final_answer>",
    sep = "\n"
  )
}

#' @keywords internal
post_tool_protocol_system_prompt <- function(use_text_tool_fallback = FALSE) {
  paste(
    "Post-tool response protocol:",
    "After tool results are provided, choose exactly one next action:",
    "If more tool work is needed, call a tool immediately.",
    "If the task is complete, answer the user directly.",
    "Do not narrate that you will continue unless you also call a tool.",
    post_tool_protocol_tool_call_instruction(use_text_tool_fallback = use_text_tool_fallback),
    "To finish, write the final user-visible answer. You may wrap it in `<final_answer>...</final_answer>`, but plain final text is also valid.",
    sep = "\n\n"
  )
}

#' @keywords internal
append_post_tool_protocol_message <- function(messages, use_text_tool_fallback = FALSE) {
  content <- paste(
    "Post-tool response protocol:",
    "Return exactly one next action:",
    post_tool_protocol_tool_call_instruction(use_text_tool_fallback = use_text_tool_fallback),
    "Or finish by writing the final answer directly. Optional compatibility form:",
    "<final_answer>",
    "Your final answer to the user.",
    "</final_answer>",
    sep = "\n\n"
  )
  c(messages, list(list(role = "user", content = content)))
}

#' @keywords internal
text_tool_protocol_correction_message <- function(result, use_text_tool_fallback = TRUE) {
  preview_source <- result$final_answer_protocol_text %||%
    result$text_tool_call_protocol_text %||%
    result$text %||%
    ""
  preview <- compact_text_preview(preview_source, width = 800)
  content <- paste(
    "Your previous response after tool results did not follow the required post-tool protocol.",
    "Do not explain the protocol. Re-emit exactly one next action.",
    "Use a tool call if more tool work is needed, or give the final answer directly if the task is complete.",
    "",
    post_tool_protocol_tool_call_instruction(use_text_tool_fallback = use_text_tool_fallback),
    "",
    "Optional final-answer compatibility form:",
    post_tool_protocol_final_answer_instruction(),
    if (nzchar(preview)) paste0("\nPrevious non-protocol response was:\n", preview) else NULL,
    sep = "\n"
  )
  list(role = "user", content = content)
}

#' @keywords internal
native_tool_calling_enabled <- function(model) {
  !identical(model$capabilities$native_tool_calling %||% TRUE, FALSE)
}

#' @keywords internal
format_tools_for_text_fallback <- function(tools) {
  if (is.null(tools) || length(tools) == 0) {
    return("")
  }

  rendered <- vapply(tools, function(tool_obj) {
    if (!inherits(tool_obj, "Tool")) {
      return("")
    }
    schema_json <- tryCatch(
      schema_to_json(tool_obj$parameters, pretty = TRUE),
      error = function(e) "{}"
    )
    paste0(
      "- ", tool_obj$name, ": ", tool_obj$description, "\n",
      "  Parameters JSON schema:\n",
      gsub("(?m)^", "  ", schema_json, perl = TRUE)
    )
  }, character(1))

  rendered <- rendered[nzchar(rendered)]
  paste(rendered, collapse = "\n\n")
}

#' @keywords internal
build_text_tool_system_prompt <- function(tools) {
  tool_defs <- format_tools_for_text_fallback(tools)
  if (!nzchar(tool_defs)) {
    return("")
  }

  paste(
    "Native API tool calling is unavailable for this model/provider.",
    "When you need a tool, emit one or more tool-call blocks in plain text using exactly this format:",
    "<tool_call>\n{\"name\":\"tool_name\",\"arguments\":{}}\n</tool_call>",
    "Do not wrap ordinary prose in `<tool_call>` blocks.",
    "After tool results are provided, emit exactly one next-action block: either another `<tool_call>` block or a `<final_answer>...</final_answer>` block. Do not write prose outside those tags.",
    paste0("Available tools:\n\n", tool_defs),
    sep = "\n\n"
  )
}

#' @keywords internal
append_text_tool_result_messages <- function(messages, result, tool_results) {
  assistant_text <- result$text %||% ""
  if (nzchar(assistant_text) && length(result$tool_calls %||% list()) == 0) {
    messages <- c(messages, list(list(role = "assistant", content = assistant_text)))
  }

  lines <- c("Tool execution results:")
  for (tr in tool_results) {
    status <- if (isTRUE(tr$is_error)) "error" else "ok"
    lines <- c(
      lines,
      paste0("- ", tr$name, " [", status, "]"),
      tr$result %||% ""
    )
  }
  lines <- c(
    lines,
    "",
    "Post-tool response protocol:",
    "Return exactly one next action:",
    "1. Continue with another tool call:",
    "<tool_call>",
    "{\"name\":\"tool_name\",\"arguments\":{}}",
    "</tool_call>",
    "2. Finish the task for the user by writing the final answer directly.",
    "Optional compatibility form:",
    "<final_answer>",
    "Your final answer to the user.",
    "</final_answer>"
  )

  messages <- c(messages, list(list(role = "user", content = paste(lines, collapse = "\n"))))
  messages
}

# Keep sync and streaming requests identical up to the transport boundary.
prepare_generation_request <- function(model, prompt, system, temperature, max_tokens, tools,
                                       require_post_tool_protocol, sandbox, skills, session,
                                       hooks, registry, ...) {
  was_null_model <- is.null(model)
  requested_model_id <- if (is.character(model) && length(model) == 1) model else NULL
  effective_model_id <- requested_model_id %||% if (was_null_model && is.null(session)) get_model() else NULL

  # Resolve model from string ID if needed
  model <- resolve_model(model, registry, type = "language")
  if (is.null(effective_model_id) && is.null(session)) {
    resolved_id <- generation_model_id(model)
    if (nzchar(resolved_id)) effective_model_id <- resolved_id
  }

  default_runtime <- if (is.null(session)) {
    configured <- model_config_runtime_options(effective_model_id)
    if (was_null_model) {
      explicit_default <- get_default_model_runtime_options()
      list(
        context_window = explicit_default$context_window %||% configured$context_window,
        max_output_tokens = explicit_default$max_output_tokens %||% configured$max_output_tokens,
        call_options = merge_call_options(
          configured$call_options %||% list(),
          explicit_default$call_options %||% list()
        )
      )
    } else {
      configured
    }
  } else {
    list()
  }
  default_call_options <- default_runtime$call_options %||% list()
  default_context_window <- default_runtime$context_window %||% NULL
  default_max_output_tokens <- default_runtime$max_output_tokens %||% NULL

  # Handle skills parameter
  skill_registry <- NULL
  if (!is.null(skills)) {
    skill_registry <- coerce_skill_registry(skills, recursive = TRUE, project_dir = getwd())

    # Add skill tools to the tools list
    skill_tools <- create_skill_tools(skill_registry)
    tools <- if (is.null(tools)) skill_tools else c(tools, skill_tools)
  }

  tools <- filter_tools_for_model_capabilities(tools, model, session = session)
  use_text_tool_fallback <- !native_tool_calling_enabled(model)
  require_post_tool_protocol <- isTRUE(require_post_tool_protocol) || isTRUE(use_text_tool_fallback)

  assembled_system <- system
  catalog_params <- merge_call_options(default_call_options, list(...))
  if (is.null(catalog_params[["context_window"]]) && !is.null(default_context_window)) {
    catalog_params$context_window <- default_context_window
  }
  catalog <- prepare_tool_catalog(tools, skill_registry, model, session, prompt,
                                  catalog_params,
                                  sandbox, use_text_tool_fallback)
  tools <- catalog$tools
  if (nzchar(catalog$prompt)) {
    system <- paste(c(system, catalog$prompt), collapse = "\n\n")
  }

  # Bind only the tools retained by the capability filter.
  dispatch <- NULL
  if (isTRUE(sandbox) && !is.null(tools) && length(tools) > 0) {
    dispatch <- new_tool_dispatch()
    parent_env <- if (!is.null(session)) session$get_envir() else NULL
    sandbox_mgr <- SandboxManager$new(
      tools = sandbox_dispatch_tools(tools, hooks, dispatch),
      parent_env = parent_env
    )
    # Inject sandbox usage instructions into system prompt
    sandbox_prompt <- create_sandbox_system_prompt(sandbox_mgr)
    system <- if (is.null(system)) sandbox_prompt else paste(system, "\n\n", sandbox_prompt, sep = "")
    # Replace all tools with the single execute_r_code meta-tool
    tools <- list(create_r_code_tool(sandbox_mgr))
  }

  # Trigger on_generation_start (input guardrail: may revise the prompt)
  if (!is.null(hooks)) {
    prompt <- with_generation_guard(hooks$trigger_generation_start(model, prompt, tools))
  }

  if (isTRUE(use_text_tool_fallback) && !is.null(tools) && length(tools) > 0) {
    tool_prompt <- build_text_tool_system_prompt(tools)
    if (nzchar(tool_prompt)) {
      system <- if (is.null(system)) tool_prompt else paste(system, "\n\n", tool_prompt, sep = "")
    }
  }
  if (isTRUE(require_post_tool_protocol) && !is.null(tools) && length(tools) > 0) {
    protocol_prompt <- post_tool_protocol_system_prompt(use_text_tool_fallback = use_text_tool_fallback)
    system <- if (is.null(system)) protocol_prompt else paste(system, "\n\n", protocol_prompt, sep = "")
  }

  # Build initial messages
  messages <- build_messages(prompt, system)
  validate_model_messages(model, messages)

  # Initial request parameters. Discovery can add tools on a later step.
  base_params <- merge_call_options(
    default_call_options,
    list(
      temperature = temperature,
      max_tokens = max_tokens,
      tools = if (isTRUE(use_text_tool_fallback)) NULL else tools,
      ...
    )
  )
  if (is.null(base_params[["context_window"]]) && !is.null(default_context_window)) {
    base_params$context_window <- default_context_window
  }

  list(model = model, messages = messages, base_params = base_params,
       tools = tools, dispatch = dispatch, discovery = catalog$state,
       assembled_system = assembled_system, require_post_tool_protocol = require_post_tool_protocol,
       use_text_tool_fallback = use_text_tool_fallback,
       default_max_output_tokens = default_max_output_tokens)
}

#' @title Generate Text
#' @description
#' Generate text using a language model. This is the primary high-level function
#' for non-streaming text generation.
#'
#' When tools are provided, the function automatically executes tool calls and
#' feeds results back to the LLM in a task-state driven runtime. `max_steps`
#' controls one execution window; the runtime may open another window or
#' finalize from tool observations instead of silently stopping at the boundary.
#'
#' @details
#' `options(aisdk.tool_discovery = TRUE)` enables per-run selection from
#' skills and tools marked `meta$defer = TRUE`. The default is off. Below
#' the smaller of 4096 estimated tokens and 10% of the context window the
#' entire catalog is kept. To tune the trigger and the number of matches,
#' use `options(aisdk.tool_discovery = list(max_tokens = 2048, limit = 3))`.
#' Explicit tool names, forced choices, core tools and tools without opt-in
#' metadata stay available. Sandbox calls retain their full catalog.
#'
#' With a reduced catalog, `tool_search` returns matching summaries and makes
#' selected schemas available on the next request. The usual approval and
#' context checks still apply. Skill bodies are read with `load_skill`.
#' `task_state$budget$discovery` records the full and initial catalog token
#' estimates and the number of searches. Search can add model calls.
#'
#' @param model Either a LanguageModelV1 object, or a string ID like "openai:gpt-4o".
#' @param prompt A character string prompt, or a list of messages.
#' @param system Optional system prompt.
#' @param temperature Sampling temperature (0-2). Default 0.7.
#' @param max_tokens Maximum tokens to generate.
#' @param tools Optional list of Tool objects for function calling.
#' @param max_steps Number of model/tool steps in one execution window.
#'   Default 1. The runtime treats this as a budget checkpoint, not as a hard
#'   task stop.
#' @param max_tool_result_errors Historical compatibility option. Tool result
#'   errors are recorded as task observations; runtime policy decides whether
#'   to continue, finalize, ask the user, or block.
#' @param require_post_tool_protocol Logical. If TRUE, after any tool results
#'   are returned the model must either make another tool call or wrap its final
#'   answer in a `<final_answer>...</final_answer>` block. This is enabled
#'   automatically for text-based tool fallback.
#' @param sandbox Logical. If TRUE, enables R-native programmatic sandbox mode.
#'   All tools are bound into an isolated R environment and replaced by a single
#'   `execute_r_code` meta-tool. The LLM writes R code to batch-invoke tools,
#'   filter data with dplyr/purrr, and return only summary results, dramatically
#'   reducing token usage and latency. Default FALSE.
#' @param skills Optional path to skills directory, or a SkillRegistry object.
#'   When provided, skill tools are auto-injected and skill summaries are added
#'   to the system prompt.
#' @param session Optional ChatSession object. When provided, tool executions
#'   run in the session's environment, enabling cross-agent data sharing.
#' @param hooks Optional HookHandler object for intercepting events.
#' @param registry Optional ProviderRegistry to use (defaults to global registry).
#' @param ... Additional model arguments. A named `context_window` sets
#'   the local token budget. The runtime checks the assembled input, including
#'   tools, before each model call. It reserves output space and a safety
#'   margin. If the result still cannot fit, the call is blocked with
#'   `context_limit`. Estimates can differ from provider token counts.
#' @return A GenerateResult with `text`, `finish_reason` and `task_state`.
#'   Only `task_state$status == "completed"` indicates completion. Truncated
#'   output keeps its original finish reason and may include partial text.
#'   `steps` counts main model turns. `all_tool_calls` lists requests and
#'   `all_tool_results` holds their outcomes. `tool_attempts` also includes
#'   nested and repaired calls. `task_state$budget$tool_calls_started` counts
#'   actual starts, excluding denied and skipped requests. Large tool results
#'   keep their local `raw_result` and expose a bounded `model_result` with
#'   a `handle_id`. `task_state$budget$requests` records input estimates and
#'   preflight decisions. `usage_records` tracks each model invocation,
#'   including policy, finalizer, and nested calls. `usage` and `cost_usd`
#'   aggregate available measurements and per-model cost estimates. Check
#'   `usage_coverage` for missing usage or prices.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   # Using hooks
#'   my_hooks <- create_hooks(
#'     on_generation_start = function(model, prompt, tools) message("Starting..."),
#'     on_tool_start = function(tool, args) message("Calling tool ", tool$name)
#'   )
#'   result <- generate_text(model, "...", hooks = my_hooks)
#' }
#' }
generate_text <- function(model = NULL,
                          prompt,
                          system = NULL,
                          temperature = 0.7,
                          max_tokens = NULL,
                          tools = NULL,
                          max_steps = 1,
                          max_tool_result_errors = 2,
                          require_post_tool_protocol = FALSE,
                          sandbox = FALSE,
                          skills = NULL,
                          session = NULL,
                          hooks = NULL,
                          registry = NULL,
                          ...) {
  request <- prepare_generation_request(
    model, prompt, system, temperature, max_tokens, tools, require_post_tool_protocol,
    sandbox, skills, session, hooks, registry, ...
  )
  run_id <- runtime_id("run_")

  result <- run_agent_runtime(
    model = request$model,
    dispatch = request$dispatch,
    discovery = request$discovery,
    assembled_system = request$assembled_system,
    messages = request$messages,
    base_params = request$base_params,
    tools = request$tools,
    session = session,
    hooks = hooks,
    stream = FALSE,
    run_id = run_id,
    max_steps = max_steps,
    max_tool_result_errors = max_tool_result_errors,
    require_post_tool_protocol = request$require_post_tool_protocol,
    use_text_tool_fallback = request$use_text_tool_fallback,
    default_max_output_tokens = request$default_max_output_tokens
  )

  finish_generation(result, request$model, hooks, session)
}

# A guardrail can itself fail with an API error. Switching models must
# never be used to bypass it or repeat the work it already observed.
with_generation_guard <- function(expr) {
  tryCatch(expr, error = function(e) {
    attr(e, "aisdk_no_replay") <- TRUE
    stop(e)
  })
}

#' @keywords internal
finish_generation <- function(result, model, hooks, session) {
  # Legacy result shapes can lack a per-model estimate.
  if (is.null(result$cost_usd) && !is.null(result$usage)) {
    result$cost_usd <- estimate_cost(result$usage, generation_model_id(model))
  }

  if (is.null(hooks)) return(result)

  # R6 hooks may mutate in place or return a new result containing only text.
  # Preserve the completed tool exchanges and accounting in either case.
  text <- result$text %||% ""
  messages <- result$messages_added %||% list()
  fields <- c("steps", "all_tool_calls", "all_tool_results", "tool_attempts", "usage",
              "usage_records", "usage_coverage", "cost_usd", "finish_reason", "task_state",
              "run_state", "run_trace", "decision", "stream_events")
  original <- lapply(fields, function(field) result[[field]])
  result <- with_generation_guard(hooks$trigger_generation_end(result))
  for (i in seq_along(fields)) {
    field <- fields[[i]]
    if (is.null(result[[field]]) && !is.null(original[[i]])) result[[field]] <- original[[i]]
  }
  # A guardrail can replace a completed answer with a terminal refusal.
  # Preserve the original accounting and any pre-existing failure.
  status <- provider_terminal_status(result$finish_reason)
  state <- result$task_state
  if (!is.null(status) && identical(state$status, "completed")) {
    result$decision <- terminal_decision(status, result$finish_reason)
    state <- task_state_set_decision(state, result$decision)
    state <- task_state_set_status(state, status, blocker = result$finish_reason)
    state$can_finalize <- FALSE
    state$details$stop_reason <- result$finish_reason
    state$details$retryable <- FALSE
    result$task_state <- state
    result$run_state <- state
  }
  if (inherits(session, "BoundedChatSession") && is.function(session$limits$verify) &&
      !identical(state$status, "completed")) result$text <- ""
  revised <- result$text %||% ""
  if (inherits(session, "BoundedChatSession") && is.function(session$limits$verify) &&
      identical(state$status, "completed") && is.null(status) &&
      (!identical(revised, text) || !is.null(session$limits$accepted_evidence))) {
    # A hook can rewrite a checked candidate. Never publish an unchecked
    # replacement or restart the worker to fix a host-side mutation.
    limits <- session$limits
    ok <- is.character(revised) && length(revised) == 1L && !is.na(revised) &&
      nzchar(trimws(revised)) && tryCatch(isTRUE(isolated_verify(
        limits, revised, limits$accepted_evidence
      )), error = function(e) FALSE)
    state$details$claim_audit <- limits$claim_audit
    result$task_state <- result$run_state <- state
    if (!ok || proc.time()[["elapsed"]] >= limits$deadline) {
      result$decision <- new_agent_decision("blocked", reason = "revision_rejected")
      state <- task_state_set_decision(state, result$decision)
      state <- task_state_set_status(state, "blocked", blocker = "revision_rejected")
      state$can_finalize <- FALSE
      state$details$stop_reason <- "revision_rejected"
      result$task_state <- result$run_state <- state
      result$finish_reason <- "blocked"
      revised <- result$text <- ""
    }
  }
  display_only <- !is.null(session) && isTRUE(session$get_metadata("display_only_revisions"))
  if (!identical(revised, text)) {
    if (display_only) {
      result$display_only_revision <- TRUE
    } else {
      last <- length(messages)
      if (last && identical(messages[[last]]$role, "assistant") &&
          !length(messages[[last]]$tool_calls) && identical(messages[[last]]$content, text)) {
        messages[[last]] <- NULL
      }
      if (nzchar(revised)) messages <- c(messages, list(list(role = "assistant", content = revised)))
      result$history_revised <- TRUE
    }
  }
  result$messages_added <- messages

  result
}

#' @keywords internal
# Respect definitive HTTP statuses and retain support for older providers
# that signal only a generic aisdk_api_error condition.
is_fallback_worthy_error <- function(e) {
  if (isTRUE(attr(e, "aisdk_no_replay")) || inherits(e, "aisdk_stream_partial_error")) return(FALSE)
  if (inherits(e, "aisdk_api_error") && !is.null(e$status)) {
    return(isTRUE(api_status_retryable(e$status)))
  }
  inherits(e, "aisdk_api_error") ||
    inherits(e, c("aisdk_stream_error", "aisdk_stream_start_error")) ||
    isTRUE(tryCatch(is_network_error_condition(e), error = function(x) FALSE))
}

#' @keywords internal
# Best-effort "provider:model" id from a model object or string, for cost lookup.
generation_model_id <- function(model) {
  if (is.character(model) && length(model) == 1L) {
    return(model)
  }
  if (inherits(model, "LanguageModelV1")) {
    return(paste0(model$provider %||% "", ":", model$model_id %||% ""))
  }
  ""
}

#' @title Generate Text over a Batch of Prompts
#' @description
#' Run `generate_text()` for each prompt in a batch, concurrently where the
#' platform supports it, with per-item error isolation — one failing prompt
#' does not abort the batch. Useful for bulk work over a dataset (e.g.
#' classify/summarize each row) and pairs with [estimate_cost()] for totals.
#'
#' @param prompts A character vector or list of prompts.
#' @param model A model (id or object) used for every prompt. Each item starts
#'   with an independent Responses cursor, including in sequential mode.
#' @param concurrency Max worker processes (default 4). Effective on
#'   Unix/macOS via `parallel::mclapply`; Windows and `concurrency = 1` run
#'   sequentially.
#' @param registry Optional ProviderRegistry.
#' @param ... Passed to every `generate_text()` call.
#' @return A list the same length and order as `prompts`; each element is a
#'   `GenerateResult`, or the error condition for a prompt that failed.
#' @export
generate_batch <- function(prompts, model = NULL, concurrency = 4L, registry = NULL, ...) {
  if (length(prompts) == 0) {
    return(list())
  }
  prompts <- if (is.list(prompts)) prompts else as.list(prompts)
  resolved <- resolve_model(model, registry, type = "language")
  run_one <- function(p) {
    tryCatch(
      generate_text(model = isolate_response_model(resolved), prompt = p, registry = registry, ...),
      error = function(e) e
    )
  }
  workers <- suppressWarnings(as.integer(concurrency))
  if (is.na(workers) || workers < 1L) workers <- 1L
  use_parallel <- workers > 1L && length(prompts) > 1L &&
    .Platform$OS.type != "windows" &&
    requireNamespace("parallel", quietly = TRUE)
  if (use_parallel) {
    # Ensure forked workers never reuse parent keep-alive sockets even if the
    # package was loaded without .onLoad (e.g. sourced directly). Do not
    # overwrite an ancestor PID if generate_batch() is called inside a fork.
    if (is.null(.aisdk_http_fork_state$owner_pid)) {
      .aisdk_http_fork_state$owner_pid <- Sys.getpid()
    }
    parallel::mclapply(prompts, run_one, mc.cores = min(workers, length(prompts)))
  } else {
    lapply(prompts, run_one)
  }
}

#' @title Generate Text with Model Fallback
#' @description
#' Try `generate_text()` with successive models on provider or transport
#' failures, including retryable blocked network results. Permanent HTTP
#' errors and guardrail errors are raised immediately. No automatic replay
#' occurs after a tool has started or partial output has been delivered.
#' Truncation, refusal and cancellation also stop fallback.
#'
#' @param prompt The prompt (character or messages list).
#' @param models A non-empty list/vector of models (ids or objects) tried in order.
#' @param ... Passed to every `generate_text()` call (system, tools, etc.).
#' @param on_fallback Optional `function(failed_model, next_model, error)` called
#'   before each fallover, e.g. to log it.
#' @return The first terminal `GenerateResult`, including a blocked result
#'   when there is no safe fallback left. Raises `aisdk_all_models_failed`
#'   if all models throw provider errors.
#' @export
generate_text_fallback <- function(prompt, models, ..., on_fallback = NULL) {
  if (length(models) == 0) {
    rlang::abort("`models` must contain at least one model.")
  }
  last_error <- NULL
  attempts <- list()
  for (i in seq_along(models)) {
    m <- models[[i]]
    result <- tryCatch(
      generate_text(model = m, prompt = prompt, ...),
      error = function(e) e
    )
    records <- if (inherits(result, "error")) attr(result, "usage_records") else result$usage_records
    for (record in records) {
      record$attempt <- i
      attempts[[record$call_id]] <- record
    }
    if (!inherits(result, "error")) {
      state <- result$task_state
      if (!isTRUE(state$details$retryable) || !identical(state$status, "blocked") ||
          !identical(state$decision$reason, "network_error") || i == length(models)) {
        if (i > 1L && length(attempts)) {
          result <- attach_call_accounting(result, attempts)
          result$task_state$budget$model_calls <- length(attempts)
          result$run_state <- result$task_state
        }
        return(result)
      }
      # Preserve the error argument of on_fallback for blocked network results.
      result <- structure(list(message = state$blocker %||% "Network error", call = NULL),
                          class = c("aisdk_api_network_error", "aisdk_api_error", "error", "condition"))
    }
    last_error <- result
    attr(last_error, "usage_records") <- unname(attempts)
    # A non-API/non-network error would recur on every model — surface it now.
    if (!is_fallback_worthy_error(result)) {
      stop(result)
    }
    if (i < length(models) && is.function(on_fallback)) {
      tryCatch(on_fallback(m, models[[i + 1L]], result), error = function(e) NULL)
    }
  }
  rlang::abort(
    c(
      sprintf("All %d model(s) failed to generate.", length(models)),
      "x" = conditionMessage(last_error %||% simpleError("unknown error"))
    ),
    class = c("aisdk_all_models_failed", "aisdk_error"),
    parent = last_error
  )
}

# Keep the typed event stream open through the output guardrail. The legacy
# text callback remains tied to each individual provider invocation.
new_stream_log <- function(listener, run_id) {
  log <- new.env(parent = emptyenv())
  if (!is.function(listener)) return(log)
  force(run_id)
  log$events <- list()
  log$step <- 0L
  log$emit <- function(type, text = NULL, done = FALSE, metadata = list()) {
    sequence <- length(log$events) + 1L
    event <- c(list(type = type, text = text, done = done, step = log$step,
                    run_id = run_id, sequence = sequence), metadata)
    event$attempt <- event$attempt %||% 1L
    log$events[[sequence]] <- event
    listener(event)
    invisible(event)
  }
  log$finish <- function(status, reason, retryable = FALSE) {
    if (isTRUE(log$done)) return(invisible(NULL))
    log$done <- TRUE
    log$emit("done", done = TRUE, metadata = list(
      status = status, reason = reason, blocked = status != "completed", retryable = retryable
    ))
  }
  log
}

#' @title Stream Text
#' @description
#' Generate text using a language model with streaming output.
#' This function provides a real-time stream of tokens through a callback.
#'
#' @details
#' See [generate_text()] for optional tool and skill discovery and
#' [execute_tool_calls()] for bounded HTTP concurrency. A streamed tool
#' call is scheduled only after its arguments have been fully received.
#'
#' @param model Either a LanguageModelV1 object, or a string ID like "openai:gpt-4o".
#' @param prompt A character string prompt, or a list of messages.
#' @param callback A function called for each text chunk: \code{callback(text, done)}.
#' @param system Optional system prompt.
#' @param temperature Sampling temperature (0-2). Default 0.7.
#' @param max_tokens Maximum tokens to generate.
#' @param tools Optional list of Tool objects for function calling.
#' @param max_steps Number of model/tool steps in one execution window.
#'   Default 1. The runtime treats this as a budget checkpoint, not as a hard
#'   task stop.
#' @param max_tool_result_errors Historical compatibility option. Tool result
#'   errors are recorded as task observations; runtime policy decides whether
#'   to continue, finalize, ask the user, or block.
#' @param require_post_tool_protocol Logical. If TRUE, after any tool results
#'   are returned the model must either make another tool call or wrap its final
#'   answer in a `<final_answer>...</final_answer>` block. This is enabled
#'   automatically for text-based tool fallback.
#' @param sandbox Logical. If TRUE, enables R-native programmatic sandbox mode.
#'   See \code{generate_text} for details. Default FALSE.
#' @param skills Optional path to skills directory, or a SkillRegistry object.
#' @param session Optional ChatSession object for shared state.
#' @param hooks Optional HookHandler object.
#' @param registry Optional ProviderRegistry to use.
#' @param renderer Optional [Renderer] for agent output. Defaults to the cli
#'   terminal backend ([create_stream_renderer()]); pass any Renderer-conforming
#'   object (e.g. from a web UI, [create_capture_renderer()], or
#'   [create_null_renderer()]) to render agent output elsewhere.
#' @param on_event Optional `function(event)` receiving typed events in place
#'   of the plain per-model `callback`. Each event includes `type`, `text`,
#'   `done`, `run_id`, `sequence`, `step`, `attempt` and `reason`. Text events
#'   include `"thinking_text"`, `"text_delta"`, `"intermediate_text"` and
#'   `"final_text"`. Tool events (`"tool_start"` and `"tool_result"`) include
#'   `tool_call_id` and `status`. One `"done"` event reports the task status
#'   and reason, including on blocking, error or cancellation.
#' @param .stream_event_callback Internal callback for typed stream events.
#'   Superseded by `on_event` when both are given.
#' @param ... Additional model arguments. A named `context_window` sets
#'   the local token budget. The runtime checks the assembled input, including
#'   tools, before each model call. It reserves output space and a safety
#'   margin. If the result still cannot fit, the call is blocked with
#'   `context_limit`. Estimates can differ from provider token counts.
#' @return A GenerateResult object accumulated from the stream, with the
#'   same per-call `usage_records` and `usage_coverage` as [generate_text()].
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   model <- create_openai()$language_model("gpt-4o")
#'   stream_text(model, "Tell me a story", callback = function(text, done) {
#'     if (!done) cat(text)
#'   })
#' }
#' }
stream_text <- function(model = NULL,
                        prompt,
                        callback = NULL,
                        system = NULL,
                        temperature = 0.7,
                        max_tokens = NULL,
                        tools = NULL,
                        max_steps = 1,
                        max_tool_result_errors = 2,
                        require_post_tool_protocol = FALSE,
                        sandbox = FALSE,
                        skills = NULL,
                        session = NULL,
                        hooks = NULL,
                        registry = NULL,
                        renderer = NULL,
                        on_event = NULL,
                        .stream_event_callback = NULL,
                        ...) {
  if (!is.null(on_event)) {
    if (!is.function(on_event)) {
      rlang::abort("`on_event` must be a function of one argument (the event list).")
    }
    .stream_event_callback <- on_event
  }
  run_id <- runtime_id("run_")
  stream_log <- new_stream_log(.stream_event_callback, run_id)
  if (is.function(stream_log$finish)) {
    on.exit({
      # Preserve the original exception even if the listener itself failed.
      status <- if (isTRUE(stream_log$cancelled)) "cancelled" else "error"
      tryCatch(stream_log$finish(status, status), error = function(e) NULL)
    }, add = TRUE)
  }
  request <- prepare_generation_request(
    model, prompt, system, temperature, max_tokens, tools, require_post_tool_protocol,
    sandbox, skills, session, hooks, registry, ...
  )

  # Agent output is rendered through the UI-agnostic Renderer contract. Default
  # to the built-in cli/terminal backend; callers (e.g. aisdk.shiny, a custom UI,
  # or a capture/null renderer) can inject any Renderer-conforming object.
  if (is.null(renderer)) {
    renderer <- create_stream_renderer()
  }

  result <- run_agent_runtime(
    model = request$model,
    dispatch = request$dispatch,
    discovery = request$discovery,
    assembled_system = request$assembled_system,
    messages = request$messages,
    base_params = request$base_params,
    tools = request$tools,
    session = session,
    hooks = hooks,
    stream = TRUE,
    callback = callback,
    renderer = renderer,
    run_id = run_id,
    max_steps = max_steps,
    max_tool_result_errors = max_tool_result_errors,
    require_post_tool_protocol = request$require_post_tool_protocol,
    use_text_tool_fallback = request$use_text_tool_fallback,
    stream_log = stream_log,
    default_max_output_tokens = request$default_max_output_tokens
  )

  result <- finish_generation(result, request$model, hooks, session)
  if (is.function(stream_log$emit)) {
    state <- result$task_state
    status <- state$status %||% provider_terminal_status(result$finish_reason) %||% "completed"
    reason <- state$decision$reason %||% result$finish_reason %||% status
    if (nzchar(result$text %||% "")) {
      stream_log$emit("final_text", text = result$text, metadata = list(
        reason = reason, status = status, blocked = status != "completed",
        already_streamed = identical(paste(stream_log$chunks, collapse = ""), result$text)
      ))
    }
    stream_log$finish(status, reason, isTRUE(state$details$retryable))
    result$stream_events <- stream_log$events
  }
  result
}

#' @title Create Embeddings
#' @description
#' Generate embeddings for text using an embedding model.
#'
#' @param model Either an EmbeddingModelV1 object, or a string ID like "openai:text-embedding-3-small".
#' @param value A character string or vector to embed. A vector is sent as one
#'   batched request rather than one call per item.
#' @param ... Provider-specific options passed to the model. For OpenAI this
#'   includes `dimensions` (truncate the output vector to fewer dimensions —
#'   text-embedding-3 models only — for cheaper storage / faster search),
#'   `encoding_format`, and `user`.
#' @param registry Optional ProviderRegistry to use.
#' @return A list with embeddings and usage information.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   model <- create_openai()$embedding_model("text-embedding-3-small")
#'   result <- create_embeddings(model, "Hello, world!")
#'   print(length(result$embeddings[[1]]))
#'
#'   # Truncated 256-dim vectors for a batch of inputs.
#'   small <- create_embeddings(model, c("apple", "orange"), dimensions = 256)
#'   print(length(small$embeddings[[1]]))
#' }
#' }
create_embeddings <- function(model, value, ..., registry = NULL) {
  model <- resolve_model(model, registry, type = "embedding")
  model$do_embed(value, ...)
}

#' @title Count Input Tokens
#' @description
#' Count the input tokens a prompt (or full message list) would use for a model,
#' as a pre-flight check before sending — e.g. to verify it fits the context
#' window or to estimate cost. Providers with a native counting endpoint
#' (Anthropic) return an exact count; others use a local heuristic estimate.
#'
#' @param model Either a LanguageModelV1 object or a string ID like
#'   "anthropic:claude-sonnet-5".
#' @param prompt A character prompt to count. Ignored when `messages` is given.
#' @param system Optional system prompt included in the count.
#' @param messages Optional pre-built message list (overrides `prompt`).
#' @param tools Optional list of Tool objects included in the count (tool
#'   definitions consume input tokens).
#' @param registry Optional ProviderRegistry to use.
#' @param ... Additional model options (e.g. `thinking`).
#' @return An integer token count.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   n <- count_tokens("anthropic:claude-sonnet-5", "Summarize the R language.")
#'   print(n)
#' }
#' }
count_tokens <- function(model = NULL, prompt = NULL, system = NULL,
                         messages = NULL, tools = NULL, registry = NULL, ...) {
  model <- resolve_model(model, registry, type = "language")
  msgs <- messages
  if (is.null(msgs)) {
    if (is.null(prompt)) {
      rlang::abort("Provide either `prompt` or `messages` to count tokens.")
    }
    msgs <- list()
  }
  # System is counted as a role="system" message so every path sees it: providers
  # (Anthropic's build_messages_body extracts system from the messages) and the
  # local estimate (which sums message content) both count it exactly once.
  if (!is.null(system) && nzchar(system)) {
    msgs <- c(list(list(role = "system", content = system)), msgs)
  }
  if (is.null(messages) && !is.null(prompt)) {
    msgs <- c(msgs, list(list(role = "user", content = prompt)))
  }
  params <- c(list(messages = msgs, tools = tools), list(...))
  model$count_tokens(params)
}

#' @keywords internal
cosine_similarity <- function(a, b) {
  a <- as.numeric(a)
  b <- as.numeric(b)
  denom <- sqrt(sum(a * a)) * sqrt(sum(b * b))
  if (!is.finite(denom) || denom == 0) {
    return(0)
  }
  sum(a * b) / denom
}

#' @title Semantic Search over Documents
#' @description
#' Rank a set of documents by semantic similarity to a query using an embedding
#' model — a self-contained retrieval primitive for RAG and just-in-time
#' context. Embeds the query and documents (one batched call) and returns the
#' top matches by cosine similarity.
#'
#' @param query The query string.
#' @param documents A character vector of documents to rank.
#' @param model An embedding model (id or object), e.g.
#'   "openai:text-embedding-3-small".
#' @param top_k Number of top documents to return (default 5).
#' @param registry Optional ProviderRegistry.
#' @return A data frame with `document`, `score` (cosine similarity), and
#'   `index` (position in `documents`), ordered by descending score.
#' @export
semantic_search <- function(query, documents, model, top_k = 5L, registry = NULL) {
  if (length(documents) == 0) {
    return(data.frame(document = character(0), score = numeric(0), index = integer(0),
                      stringsAsFactors = FALSE))
  }
  if (!is.character(query) || length(query) != 1L || !nzchar(query)) {
    rlang::abort("`query` must be a single non-empty string.")
  }
  embeddings <- create_embeddings(model, c(query, documents), registry = registry)$embeddings
  if (length(embeddings) != length(documents) + 1L) {
    rlang::abort("Embedding model returned an unexpected number of vectors.")
  }
  query_vec <- embeddings[[1]]
  scores <- vapply(embeddings[-1], function(v) cosine_similarity(query_vec, v), numeric(1))
  ord <- order(scores, decreasing = TRUE)
  keep <- utils::head(ord, min(as.integer(top_k), length(documents)))
  data.frame(
    document = documents[keep],
    score = scores[keep],
    index = keep,
    stringsAsFactors = FALSE
  )
}

# --- Internal Helper Functions ---

#' @keywords internal
handle_network_error <- function(e, rethrow = TRUE) {
  # Check for common network error patterns
  is_network_error <- is_network_error_condition(e)

  if (is_network_error) {
    message("Network connection interrupted. Check completed tool actions before retrying.")
  }

  if (isTRUE(rethrow)) {
    rlang::cnd_signal(e)
  }

  invisible(is_network_error)
}

#' @keywords internal
resolve_model <- function(model, registry = NULL, type = c("language", "embedding", "image")) {
  type <- match.arg(type)

  if (is.null(model)) {
    if (type == "language") {
      model <- get_model()
    } else if (type == "image") {
      rlang::abort("No image model configured. Please supply `model` explicitly.")
    } else {
      rlang::abort("No embedding model configured. Please supply `model` explicitly.")
    }
  }

  if (is.character(model)) {
    # Model is a string ID, resolve from registry
    reg <- registry %||% get_default_registry()
    if (type == "language") {
      model <- reg$language_model(model)
    } else if (type == "image") {
      model <- reg$image_model(model)
    } else {
      model <- reg$embedding_model(model)
    }
  }

  # Validate model type
  expected_class <- switch(type,
    language = "LanguageModelV1",
    embedding = "EmbeddingModelV1",
    image = "ImageModelV1"
  )
  if (!inherits(model, expected_class)) {
    rlang::abort(paste0("Expected a ", expected_class, " object."))
  }

  if (identical(type, "language")) {
    model <- enrich_language_model_capabilities(model)
  }

  model
}

#' @keywords internal
enrich_language_model_capabilities <- function(model) {
  if (!inherits(model, "LanguageModelV1")) {
    return(model)
  }

  provider <- model$provider %||% NULL
  model_id <- model$model_id %||% NULL
  if (is.null(provider) || is.null(model_id) || !nzchar(provider) || !nzchar(model_id)) {
    return(model)
  }

  info <- tryCatch(
    resolve_known_model_info(provider, model_id),
    error = function(e) NULL
  )
  config_caps <- info$capabilities %||% list()
  if (length(config_caps) == 0) {
    return(model)
  }

  model$capabilities <- utils::modifyList(
    config_caps,
    model$capabilities %||% list(),
    keep.null = TRUE
  )
  model
}

#' @keywords internal
model_capability_value <- function(model, capability, registry = NULL) {
  if (inherits(model, "LanguageModelV1")) {
    model <- enrich_language_model_capabilities(model)
    caps <- model$capabilities %||% list()
    return(caps[[capability]] %||% NULL)
  }

  if (!is.character(model) || length(model) == 0 || !nzchar(model[[1]])) {
    return(NULL)
  }

  model_id <- model[[1]]
  sep_pos <- regexpr(":", model_id, fixed = TRUE)
  if (sep_pos < 1) {
    return(NULL)
  }

  provider <- substr(model_id, 1, sep_pos - 1)
  provider_model <- substr(model_id, sep_pos + 1, nchar(model_id))
  info <- tryCatch(
    resolve_known_model_info(provider, provider_model),
    error = function(e) NULL
  )
  caps <- info$capabilities %||% list()
  caps[[capability]] %||% NULL
}

#' Does a Model Explicitly Lack a Capability?
#'
#' Looks up the model's metadata and returns `TRUE` only when the capability
#' flag is explicitly `FALSE` (unknown capabilities are not treated as
#' unavailable). Part of the package-author extension API.
#'
#' @param model A model id string (`"provider:model"`) or model object.
#' @param capability Capability flag name, e.g. `"native_tools"`.
#' @param registry Optional provider registry to resolve against.
#' @return `TRUE` if the capability is explicitly marked unavailable.
#' @keywords internal
#' @export
model_capability_explicitly_unavailable <- function(model, capability, registry = NULL) {
  identical(model_capability_value(model, capability, registry = registry), FALSE)
}

#' @keywords internal
tool_required_model_capabilities <- function(tool_obj) {
  if (is.null(tool_obj) || is.null(tool_obj$meta) || !is.list(tool_obj$meta)) {
    return(character(0))
  }

  req <- tool_obj$meta$required_model_capabilities %||%
    tool_obj$meta$requires_model_capabilities %||%
    character(0)
  unique(as.character(req))
}

#' @keywords internal
tool_model_capability_route <- function(tool_obj) {
  if (is.null(tool_obj) || is.null(tool_obj$meta) || !is.list(tool_obj$meta)) {
    return(NULL)
  }

  route <- tool_obj$meta$model_capability_route %||%
    tool_obj$meta$capability_model_route %||%
    tool_obj$meta$model_route %||%
    NULL

  if (is.null(route) || !is.character(route) || length(route) != 1 || !nzchar(trimws(route))) {
    return(NULL)
  }
  normalize_capability_name(route)
}

#' @keywords internal
tool_has_compatible_capability_route <- function(tool_obj, required_model_capabilities, session = NULL) {
  route <- tool_model_capability_route(tool_obj)
  if (is.null(route)) {
    return(FALSE)
  }

  selected <- select_model_ref_for_capability(
    capability = route,
    session = session,
    fallback_model = NULL,
    default_model = NULL
  )
  if (is.null(selected$model)) {
    return(FALSE)
  }

  !any(vapply(
    required_model_capabilities,
    function(capability) model_ref_capability_explicitly_unavailable(selected$model, capability),
    logical(1)
  ))
}

#' @keywords internal
filter_tools_for_model_capabilities <- function(tools, model, session = NULL) {
  if (is.null(tools) || length(tools) == 0) {
    return(tools)
  }

  filtered <- Filter(function(tool_obj) {
    req <- tool_required_model_capabilities(tool_obj)
    if (length(req) == 0) {
      return(TRUE)
    }

    unavailable <- vapply(
      req,
      function(capability) model_capability_explicitly_unavailable(model, capability),
      logical(1)
    )

    if (!any(unavailable)) {
      return(TRUE)
    }

    tool_has_compatible_capability_route(tool_obj, req, session = session)
  }, tools)

  if (length(filtered) == 0) {
    return(list())
  }
  filtered
}

#' @keywords internal
build_messages <- function(prompt, system = NULL) {
  if (is.list(prompt) && all(sapply(prompt, function(x) is.list(x) && "role" %in% names(x)))) {
    # prompt is already a list of messages
    messages <- prompt
    if (!is.null(system)) {
      messages <- c(list(list(role = "system", content = system)), messages)
    }
  } else if (is.character(prompt)) {
    # prompt is a string
    messages <- list()
    if (!is.null(system)) {
      messages <- c(messages, list(list(role = "system", content = system)))
    }
    messages <- c(messages, list(list(role = "user", content = prompt)))
  } else {
    rlang::abort("prompt must be a character string or a list of message objects.")
  }

  messages
}

#' @keywords internal
build_messages_added <- function(messages,
                                 initial_len,
                                 final_text = NULL,
                                 final_reasoning = NULL,
                                 preserve_reasoning_content = FALSE) {
  messages_added <- list()
  if (length(messages) > initial_len) {
    messages_added <- messages[(initial_len + 1):length(messages)]
  }

  if (!is.null(final_text) && nzchar(final_text)) {
    final_message <- list(role = "assistant", content = final_text)
    if (!is.null(final_reasoning) && nzchar(final_reasoning)) {
      if (isTRUE(preserve_reasoning_content)) {
        final_message$reasoning_content <- final_reasoning
      } else {
        final_message$reasoning <- final_reasoning
      }
    }
    messages_added <- c(messages_added, list(final_message))
  }

  messages_added
}

# Null-coalescing operator (if not already defined)
if (!exists("%||%")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

#' @keywords internal
print_tool_execution <- function(name, arguments) {
  cli_tool_start(name, arguments)
}

#' @keywords internal
print_tool_result <- function(name, result, success = TRUE, raw_result = result) {
  cli_tool_result(name, result, success = success, raw_result = raw_result)
}
