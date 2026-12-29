# Each model invocation contributes one record, regardless of how many stream
# snapshots it produced. Runs started inside a tool also publish to its parent.
# The active parent is scoped to synchronous tool execution only. Restore it
# on every exit, including errors, interrupts, and nested tool calls.
.tool_scope <- new.env(parent = emptyenv())
new_request_scope <- function(run_id, model, session, params, default_output = NULL) {
  scope <- new.env(parent = emptyenv())
  scope$run_id <- run_id
  scope$session <- session
  scope$branch <- if (is.null(session)) "main" else session$get_metadata("console_branch_id", "main")
  scope$window <- runtime_window(model, session, params)
  scope$output <- if (!is.null(session)) {
    session$get_model_options()$max_output_tokens %||% default_output
  } else {
    default_output
  }
  scope$records <- list()
  scope$requests <- list()
  scope$saved_tokens <- 0
  scope$parent <- .tool_scope$current
  if (inherits(session, "BoundedChatSession")) scope$limits <- session$limits
  scope
}

with_parent_run <- function(parent, expr) {
  previous <- .tool_scope$current
  on.exit(.tool_scope$current <- previous, add = TRUE)
  .tool_scope$current <- parent
  force(expr)
}

usage_total <- function(usage) {
  (usage$prompt_tokens %||% 0) + (usage$completion_tokens %||% 0) +
    (usage$cache_read_input_tokens %||% 0) + (usage$cache_creation_input_tokens %||% 0)
}

normalize_call_usage <- function(usage) {
  if (!length(usage)) return(NULL)
  if (!any(c("prompt_tokens", "completion_tokens", "total_tokens",
             "cache_read_input_tokens", "cache_creation_input_tokens") %in% names(usage))) {
    return(NULL)
  }
  usage <- openai_usage_with_cache(usage)
  usage$reasoning_tokens <- usage$reasoning_tokens %||% usage$completion_tokens_details$reasoning_tokens
  usage$total_tokens <- usage$total_tokens %||% usage_total(usage)
  usage
}

agent_runtime_sum_usage <- function(acc, usage) {
  if (is.null(usage)) return(acc)
  acc <- acc %||% list(prompt_tokens = 0, completion_tokens = 0, total_tokens = 0)
  fields <- c("prompt_tokens", "completion_tokens", "total_tokens", "reasoning_tokens",
              "cached_tokens", "cache_read_input_tokens", "cache_creation_input_tokens")
  for (field in intersect(fields, names(usage))) {
    acc[[field]] <- (acc[[field]] %||% 0) + (usage[[field]] %||% 0)
  }
  acc
}

record_model_call <- function(scope, model, params, purpose, callback = NULL) {
  index <- length(scope$requests)
  call_id <- runtime_id("call_")
  id <- generation_model_id(model)
  response <- NULL
  on.exit({
    raw <- response$usage
    usage <- normalize_call_usage(raw)
    price <- if (!is.null(usage$prompt_tokens) && !is.null(usage$completion_tokens)) {
      estimate_cost(usage, id)
    } else NA_real_
    check <- scope$requests[[index]]
    check$call_id <- call_id
    if (!is.null(usage$prompt_tokens)) {
      check$actual_input <- usage$prompt_tokens + (usage$cache_read_input_tokens %||% 0) +
        (usage$cache_creation_input_tokens %||% 0)
      check$estimate_error <- check$actual_input - check$estimated_tokens
      # Online tokenizer calibration (skip Responses cursor deltas where
      # server-side history makes actual_input larger than raw_estimated_tokens).
      if (identical(purpose, "main") && is.null(responses_cursor_size(model))) {
        update_token_calibration_factor(
          session = scope$session,
          model_id = id,
          raw_estimated = check$raw_estimated_tokens %||% check$estimated_tokens,
          actual_input = check$actual_input
        )
      }
    }
    scope$requests[[index]] <- check
    record <- list(call_id = call_id, run_id = scope$run_id, parent_run_id = scope$parent$run_id,
                   purpose = purpose, model_id = id, attempt = 1L,
                   finish_reason = response$finish_reason %||% if (is.null(response)) "error",
                   usage = usage, raw_usage = raw, cost_usd = price)
    target <- scope
    while (!is.null(target)) {
      target$records[[call_id]] <- record
      target <- target$parent
    }
  }, add = TRUE)
  response <- if (is.null(callback)) model$do_generate(params) else model$do_stream(params, callback)
  response
}

auxiliary_model_call <- function(scope, model, params, purpose) {
  model <- isolate_response_model(model)
  if (is.null(scope)) return(model$do_generate(params))
  params <- prepare_model_request(scope, model, params, purpose, length(params$messages))
  record_model_call(scope, model, params, purpose)
}

attach_call_accounting <- function(result, records) {
  records <- unname(records)
  costs <- vapply(records, function(x) x$cost_usd, numeric(1))
  known <- vapply(records, function(x) !is.null(x$usage), logical(1))
  usage <- NULL
  for (r in records) usage <- agent_runtime_sum_usage(usage, r$usage)
  result$usage <- usage
  result$usage_records <- records
  result$usage_coverage <- list(model_calls = length(records), known_calls = sum(known),
                                priced_calls = sum(is.finite(costs)),
                                complete = length(records) > 0 && all(is.finite(costs)))
  result$cost_usd <- if (all(is.na(costs))) NA_real_ else sum(costs, na.rm = TRUE)
  result
}
