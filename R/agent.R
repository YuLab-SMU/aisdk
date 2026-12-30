#' @title Agent System: Multi-Agent Orchestration
#' @description
#' Agent R6 class for building multi-agent systems. An Agent is a stateless
#' worker unit that holds capability (tools, persona) while the Session holds
#' conversation state.
#' @name agent
NULL

#' @title Agent Class
#' @description
#' R6 class representing an AI agent. Agents are the worker units in the

#' multi-agent architecture. Each agent has a name, description (for semantic
#' routing), system prompt (persona), and a set of tools it can use.
#'
#' Key design principle: Agents are stateless regarding conversation history.
#' The ChatSession holds the shared state (history, memory, environment).
#' @export
Agent <- R6::R6Class(
  "Agent",
  public = list(
    #' @field name Unique identifier for this agent.
    name = NULL,

    #' @field description Description of the agent's capability.
    #'   This is the "API" that the LLM Manager uses for semantic routing.
    description = NULL,

    #' @field system_prompt The agent's persona/instructions.
    system_prompt = NULL,

    #' @field tools List of Tool objects this agent can use.
    tools = NULL,

    #' @field skill_registry Optional registry of local skills available to the agent.
    skill_registry = NULL,

    #' @field model Default model ID for this agent.
    model = NULL,

    #' @field capability_models Optional capability-specific model routes.
    capability_models = NULL,

    #' @description Initialize a new Agent.
    #' @param name Unique name for this agent (e.g., "DataCleaner", "Visualizer").
    #' @param description A clear description of what this agent does.
    #'   This is used by the Manager LLM to decide which agent to delegate to.
    #' @param system_prompt Optional system prompt defining the agent's persona.
    #' @param tools Optional list of Tool objects the agent can use.
    #' @param skills Optional character vector of skill paths or "auto" to discover skills.
    #'   When provided, this automatically loads skills, creates tools, and updates the system prompt.
    #' @param model Optional default model ID for this agent.
    #' @param capability_models Optional named list of capability-specific model routes.
    #' @return An Agent object.
    initialize = function(name,
                          description,
                          system_prompt = NULL,
                          tools = NULL,
                          skills = NULL,
                          model = NULL,
                          capability_models = NULL) {
      if (missing(name) || !is.character(name) || nchar(name) == 0) {
        rlang::abort("Agent 'name' is required and must be a non-empty string.")
      }
      if (missing(description) || !is.character(description) || nchar(description) == 0) {
        rlang::abort("Agent 'description' is required and must be a non-empty string.")
      }

      self$name <- name
      self$description <- description
      self$model <- model
      self$capability_models <- normalize_capability_model_routes(capability_models %||% list())

      # Handle skills
      skill_prompt <- NULL
      skill_tools <- list()

      if (!is.null(skills)) {
        registry <- coerce_skill_registry(skills, recursive = TRUE, project_dir = getwd())

        if (registry$count() > 0) {
          # Generate prompt section
          skill_prompt <- registry$generate_prompt_section()
        }

        if (registry$count() > 0 || nrow(registry$list_roots()) > 0) {
          # Create tools
          skill_tools <- create_skill_tools(registry)
          self$skill_registry <- registry
        }
      }

      # Combine system prompt
      if (!is.null(skill_prompt) && nzchar(skill_prompt)) {
        system_prompt <- if (is.null(system_prompt)) {
          skill_prompt
        } else {
          paste(system_prompt, "\n\n", skill_prompt, sep = "")
        }
      }

      self$system_prompt <- system_prompt
      self$tools <- c(tools %||% list(), skill_tools)
    },

    #' @description Run the agent with a given task.
    #' @param task The task instruction (natural language).
    #' @param session Optional ChatSession for shared state. If NULL, a temporary
    #'   session is created.
    #' @param context Optional additional context to inject (e.g., from parent agent).
    #' @param model Optional model override. Uses session's model if not provided.
    #' @param max_steps Steps per execution window. Default 10.
    #' @param ... Additional arguments passed to generate_text.
    #' @return A GenerateResult object from generate_text.
    run = function(task,
                   session = NULL,
                   context = NULL,
                   model = NULL,
                   max_steps = 10,
                   ...) {
      # Build the effective system prompt with context injection
      effective_system <- private$build_system_prompt(context, session)

      # Determine the model to use
      if (is.null(model)) {
        if (!is.null(session)) {
          # Try to get model from session
          model <- session$get_model_id()
        }
        if (is.null(model)) {
          # Try to get model from agent's default
          model <- self$model
        }
        if (is.null(model)) {
          rlang::abort("No model specified. Provide 'model' argument, use a session with a model, or set agent default model.")
        }
      }

      # Execute the ReAct loop using the core API
      # Pass session so tools can access/modify the shared environment
      result <- generate_text(
        model = model,
        prompt = task,
        system = effective_system,
        tools = self$tools,
        max_steps = max_steps,
        session = session,
        ...
      )

      if (!is.null(session)) private$record_outcome(session, task, result)

      result
    },

    #' @description Execute a standalone task with fresh history, model cursor,
    #'   memory and R bindings. Only the agent's system prompt and the supplied
    #'   task are sent initially. No parent tools or session are inherited.
    #'   Trusted tool closures can still access external state. This is not an
    #'   OS sandbox. Check `result$task_state$status` before using the text.
    #' @param task A single non-empty instruction.
    #' @param allowed_tools Names of explicitly permitted tools. Every selected
    #'   tool must also have `meta$delegatable = TRUE`. Defaults to none.
    #' @param max_turns Upper bound on model calls including nested calls.
    #' @param max_tool_calls Upper bound on tool starts, including nested calls.
    #' @param max_tokens Output token limit requested per model call.
    #' @param timeout Time budget in seconds. Checked between operations and
    #'   passed to model transports. R tools must cooperate.
    #' @param hooks Optional host-supplied hooks for this task.
    #' @param direct_tool Optionally require one exact invocation of the sole
    #'   allowed tool. Its successful, non-empty string result becomes the
    #'   answer without another model call. Use only for tools whose entire
    #'   text output is safe to disclose. Other outcomes block the task.
    #' @param reserve_final_turn If TRUE, show remaining calls to a tool-using
    #'   worker and withhold tools on the last turn or once no starts remain.
    #'   An over-budget batch still blocks the run. Requires at least two
    #'   turns and cannot be combined with `direct_tool`. NULL reserves a
    #'   report for tool workers with at least five turns. Set FALSE to let
    #'   the worker keep using tools through the last turn.
    #' @param verify Optional trusted read-only function of the candidate
    #'   answer text. Inspect independent evidence and return TRUE to accept.
    #'   Return [verify_claims()] directly for per-claim audits and feedback.
    #'   Errors, invalid check results and rejected answers block completion.
    #'   Never evaluate model output in the host process. Incompatible with
    #'   `direct_tool`. A changed answer from a generation-end hook must
    #'   also pass before release.
    #' @param repair_hint Optional fixed instruction from the host. On a
    #'   literal FALSE from `verify`, allow one correction within the original
    #'   limits. The worker can still use permitted tools, so enable only
    #'   where additional actions are safe. A report-only correction never
    #'   restores tools.
    #' @param checkpoint Optional trusted, read-only zero-argument function.
    #'   Return NULL while work is pending or a stable, non-empty string of
    #'   up to 8192 characters summarizing independently checked evidence
    #'   for this exact task and input revision. To keep work pending with
    #'   an actionable diagnostic, return `list(feedback = "Check the labels")`.
    #'   Supply trusted instructions of at most 1024 characters. Never copy
    #'   untrusted tool output into feedback. Only the current request sees
    #'   the diagnostic. It cannot reopen tools. Requires `verify`. Checked
    #'   before model calls and again at release. Evidence goes to the model
    #'   as data and closes tool access, even when present on entry. To
    #'   resume reporting after a stop, bind the same validated artifacts in
    #'   a new call with an explicit budget and no allowed tools. Never send
    #'   secrets. Missing, invalid or changed evidence blocks publication.
    #' @param compact_report When TRUE, send just the initial instructions,
    #'   the checked checkpoint and current correction on tool-free report
    #'   calls. The host must supply self-contained evidence. Full local
    #'   history and accounting are retained. Requires `checkpoint`.
    #' @param render_report Optional trusted, deterministic function of a
    #'   completed checkpoint. Use when evidence fully determines the report.
    #'   It returns a single report string without another model call. Use an
    #'   independent `verify` returning [verify_claims()] to check all lines
    #'   before publication. Both callbacks must be read-only. A missing or
    #'   changed snapshot, invalid report or failed check blocks release.
    #'   Incompatible with `repair_hint` and `compact_report = TRUE`. Leaves
    #'   a model turn unused when the checkpoint is already available.
    #' @param review Optional [delivery_review()] policy. Replaces checkpoint,
    #'   verify, repair_hint and render_report. Uses compact evidence for
    #'   reporting. Includes all review requests in the existing budget.
    #' @param recover If TRUE, allow one extra attempt at a failed stateless
    #'   model request within the original limits. Only before a tool starts
    #'   or once tools are disabled for reporting. A truncated or network-
    #'   interrupted tool-free review can also use this shared retry. It
    #'   repeats only that request, preserving protected report calls.
    #'   A persistent review outage blocks with `review_transport`.
    #'   No stream, tool action,
    #'   refusal or stateful request is replayed.
    #' @details A truncated native tool batch never starts. When possible,
    #'   the worker gets one opportunity to issue a smaller request from
    #'   the last complete history. After a successful tool result, an
    #'   output-limit stop with no text or calls may use one remaining turn
    #'   to report without tools. A truncated checkpoint report can also
    #'   be regenerated once from scratch within budget. When verification
    #'   is enabled, a blocked result never returns a partial report in text.
    #'   With recovery enabled and a pending checkpoint, an empty output-limit
    #'   stop can use the single batch replacement for one new tool call.
    #'   There must be room for that call and a final check. Exact repeats
    #'   of earlier tool signatures and multiple replacement calls are blocked.
    #'   Only allow tools whose side effects the host can safely control.
    #' @return A generation result with task state and usage.
    run_isolated = function(task, allowed_tools = character(), max_turns = 3L,
                            max_tool_calls = 2L, max_tokens = 1024L, timeout = 60,
                            hooks = NULL, direct_tool = NULL, reserve_final_turn = NULL,
                            verify = NULL, repair_hint = NULL, checkpoint = NULL,
                            recover = FALSE, compact_report = FALSE,
                            render_report = NULL, review = NULL) {
      if (!is.character(task) || length(task) != 1L || is.na(task) || !nzchar(trimws(task))) {
        rlang::abort("Delegation requires a non-empty task.")
      }
      if (is.null(self$model)) rlang::abort("Set the worker model before delegation.")
      for (n in list(max_turns, max_tool_calls, max_tokens)) {
        if (!is.numeric(n) || length(n) != 1L || !is.finite(n) ||
            n < 0 || n > .Machine$integer.max || n != floor(n)) {
          rlang::abort("Worker limits must be finite non-negative integers.")
        }
      }
      if (max_tokens == 0 || !is.numeric(timeout) || length(timeout) != 1L ||
          !is.finite(timeout) || timeout <= 0) {
        rlang::abort("Worker max_tokens and timeout must be positive and finite.")
      }
      available <- vapply(self$tools, function(t) t$name, character(1))
      if (!is.character(allowed_tools) || anyNA(allowed_tools) || any(!nzchar(allowed_tools)) ||
          anyDuplicated(allowed_tools) || anyDuplicated(available) ||
          !all(allowed_tools %in% available)) {
        rlang::abort("Expected unique, known tool names in allowed_tools.")
      }
      selected <- self$tools[match(allowed_tools, available)]
      if (any(!vapply(selected, function(t) isTRUE(t$meta[["delegatable"]]), logical(1)))) {
        rlang::abort("Every allowed tool must explicitly opt in with meta$delegatable = TRUE.")
      }
      automatic <- is.null(reserve_final_turn)
      if (automatic) {
        reserve_final_turn <- is.null(direct_tool) && max_turns >= 5L && length(selected) > 0L
      }
      if (!isTRUE(reserve_final_turn) && !isFALSE(reserve_final_turn)) {
        rlang::abort("reserve_final_turn must be TRUE or FALSE.")
      }
      if (!is.null(review)) {
        if (!inherits(review, "aisdk_delivery_review") || !is.null(checkpoint) ||
            !is.null(verify) || !is.null(render_report) || !is.null(repair_hint) ||
            !is.null(direct_tool)) {
          rlang::abort("Use a delivery_review without competing delivery policies.")
        }
        checkpoint <- review$checkpoint
        verify <- review$verify
        compact_report <- TRUE
        repair_hint <- "Revise the report from the checked evidence. Omit unsupported claims."
      }
      if ((!isTRUE(compact_report) && !isFALSE(compact_report)) ||
          (isTRUE(compact_report) && is.null(checkpoint))) {
        rlang::abort("compact_report requires a boolean and a checkpoint when enabled.")
      }
      if (!is.null(render_report) &&
          (!is.function(render_report) || !is.function(checkpoint) ||
           !is.null(repair_hint) || isTRUE(compact_report))) {
        rlang::abort("render_report needs a function and checkpoint, without repair_hint or compact_report.")
      }
      if (!isTRUE(recover) && !isFALSE(recover)) rlang::abort("recover must be TRUE or FALSE.")
      if (isTRUE(recover) && !is.null(direct_tool)) {
        rlang::abort("recover cannot be combined with direct_tool.")
      }
      if (!is.null(checkpoint) && (!is.function(checkpoint) || !is.function(verify))) {
        rlang::abort("checkpoint requires a function and verify.")
      }
      if (reserve_final_turn && (max_turns < 2L || !is.null(direct_tool))) {
        rlang::abort("reserve_final_turn needs two or more turns without direct_tool.")
      }
      if (!is.null(verify) && (!is.function(verify) || !is.null(direct_tool))) {
        rlang::abort("verify requires a function and cannot be combined with direct_tool.")
      }
      if (!is.null(repair_hint) && (is.null(verify) || !is.character(repair_hint) ||
          length(repair_hint) != 1L || is.na(repair_hint) || !nzchar(trimws(repair_hint)))) {
        rlang::abort("repair_hint requires verify and a non-empty string.")
      }
      if (!is.null(direct_tool)) {
        if (length(allowed_tools) != 1L || !identical(direct_tool, unname(allowed_tools))) {
          rlang::abort("direct_tool must be the sole allowed tool.")
        }
        max_turns <- min(max_turns, 1L)
        max_tool_calls <- min(max_tool_calls, 1L)
      }
      limits <- list(max_turns = max_turns, max_model_calls = max_turns,
                     strict_tools = TRUE, direct_tool = direct_tool,
                     review = review, review_cap = max_tokens,
                     reserve_final_turn = reserve_final_turn, automatic = automatic,
                     checkpoint = checkpoint, recover = recover, compact_report = compact_report,
                     verify = verify, repair_hint = repair_hint, render_report = render_report,
                     max_tool_calls = max_tool_calls, tool_starts = 0L,
                     deadline = proc.time()[["elapsed"]] + timeout)
      session <- BoundedChatSession$new(limits, model = self$model)
      generate_text(
        model = session$get_model(), prompt = task, system = self$system_prompt,
        tools = selected, session = session, hooks = hooks,
        max_steps = max(1L, max_turns), max_tokens = max_tokens
      )
    },

    #' @description Run the agent with streaming output.
    #' @param task The task instruction (natural language).
    #' @param callback Function to handle streaming chunks: callback(text, done).
    #' @param session Optional ChatSession for shared state.
    #' @param context Optional additional context to inject.
    #' @param model Optional model override.
    #' @param max_steps Steps per execution window. Default 10.
    #' @param ... Additional arguments passed to stream_text.
    #' @return A GenerateResult object (accumulated).
    stream = function(task,
                      callback = NULL,
                      session = NULL,
                      context = NULL,
                      model = NULL,
                      max_steps = 10,
                      ...) {
      # Build the effective system prompt with context injection
      effective_system <- private$build_system_prompt(context, session)

      # Determine the model to use
      if (is.null(model)) {
        if (!is.null(session)) {
          model <- session$get_model_id()
        }
        if (is.null(model)) {
          # Try to get model from agent's default
          model <- self$model
        }
        if (is.null(model)) {
          rlang::abort("No model specified. Provide 'model' argument, use a session with a model, or set agent default model.")
        }
      }

      # Execute the streaming ReAct loop
      result <- stream_text(
        model = model,
        prompt = task,
        callback = callback,
        system = effective_system,
        tools = self$tools,
        max_steps = max_steps,
        session = session,
        ...
      )

      if (!is.null(session)) private$record_outcome(session, task, result)

      invisible(result)
    },

    #' @description Convert this agent to a Tool.
    #' @details
    #' This allows the agent to be used as a delegate target by a Manager agent.
    #' The tool wraps the agent's run() method and uses the agent's description
    #' for semantic routing.
    #' @return A Tool object that wraps this agent.
    as_tool = function() {
      agent_ref <- self
      tool(
        name = paste0("delegate_to_", self$name),
        description = paste0(
          "Delegate a task to the ", self$name, " agent. ",
          self$description
        ),
        parameters = z_object(
          task = z_string("The task to delegate to this agent."),
          context = z_string("Optional additional context for the agent."),
          .required = "task"
        ),
        meta = list(delegatable = FALSE),
        execute = function(task, context = NULL) {
          if (missing(task) || !is.character(task) || length(task) != 1L ||
              is.na(task) || !nzchar(trimws(task))) {
            rlang::abort("Delegation requires a non-empty task.")
          }
          model <- isolate_response_model(agent_ref$model)
          result <- agent_ref$run(task = task, context = context, model = model)
          if (!identical(result$task_state$status, "completed")) {
            rlang::abort(paste("Delegated task stopped:", result$decision$reason %||% result$task_state$status))
          }
          # Return the text result for the Manager to process
          result$text
        }
      )
    },

    #' @description Create a stateful ChatSession from this agent.
    #' @param model Optional model override.
    #' @param ... Additional arguments passed to ChatSession$new.
    #' @return A ChatSession object initialized with this agent's config.
    create_session = function(model = NULL, ...) {
      ChatSession$new(
        model = model,
        agent = self,
        ...
      )
    },

    #' @description Print method for Agent.
    print = function() {
      cat("<Agent>\n")
      cat("  Name:", self$name, "\n")
      cat("  Description:", substr(self$description, 1, 60), "...\n")
      cat("  System Prompt:", if (!is.null(self$system_prompt)) "defined" else "none", "\n")
      cat("  Tools:", length(self$tools), "tools\n")
      invisible(self)
    }
  ),
  private = list(
    record_outcome = function(session, task, result) {
      prefix <- paste0("agent_", self$name, "_last_")
      status <- result$task_state$status %||% "error"
      session$set_memory(paste0(prefix, "task"), task)
      session$set_memory(paste0(prefix, "status"), status)
      session$set_memory(paste0(prefix, "result"), if (identical(status, "completed")) result$text)
    },

    # Build the effective system prompt with context injection.
    build_system_prompt = function(context = NULL, session = NULL) {
      parts <- character(0)

      # Add base system prompt if defined
      if (!is.null(self$system_prompt)) {
        parts <- c(parts, self$system_prompt)
      }

      # Add context injection if provided
      if (!is.null(context)) {
        context_block <- paste0(
          "\n\n[CURRENT CONTEXT]\n",
          context
        )
        parts <- c(parts, context_block)
      }

      # Add session environment summary if provided
      if (!is.null(session)) {
        session_info <- character(0)

        # Summarize shared environment
        env_vars <- session$list_envir()
        if (length(env_vars) > 0) {
          env_summary <- paste(sapply(env_vars, function(v) {
            obj <- session$get_envir()[[v]]
            paste0("- ", v, " (", paste(class(obj), collapse = ", "), ")")
          }), collapse = "\n")
          session_info <- c(session_info, "Objects in shared environment:", env_summary)
        }

        # Summarize shared memory
        mem_keys <- session$list_memory()
        if (length(mem_keys) > 0) {
          # Filter out internal keys like 'agent_..._last_task' to reduce noise, if desired.
          # For now, we list everything to be transparent.
          mem_summary <- paste0("- ", mem_keys, collapse = "\n")
          session_info <- c(session_info, "Keys in shared memory:", mem_summary)
        }

        if (length(session_info) > 0) {
          session_block <- paste0(
            "\n\n[SHARED SESSION CONTEXT]\n",
            "The following objects and memory are available in the shared session. You can use available tools to access them.\n",
            paste(session_info, collapse = "\n")
          )
          parts <- c(parts, session_block)
        }
      }

      if (length(parts) == 0) {
        return(NULL)
      }

      paste(parts, collapse = "\n")
    }
  )
)

#' @title Create an Agent
#' @description
#' Factory function to create a new Agent object.
#' @param name Unique name for this agent.
#' @param description A clear description of what this agent does.
#' @param system_prompt Optional system prompt defining the agent's persona.
#' @param tools Optional list of Tool objects the agent can use.
#' @param skills Optional character vector of skill paths or "auto".
#' @param model Optional default model ID for this agent.
#' @param capability_models Optional named list of capability-specific model routes.
#' @return An Agent object.
#' @export
#' @examples
#' \donttest{
#' if (interactive()) {
#'   # Create a simple math agent
#'   math_agent <- create_agent(
#'     name = "MathAgent",
#'     description = "Performs arithmetic calculations",
#'     system_prompt = "You are a math assistant. Return only numerical results."
#'   )
#'
#'   # Run the agent
#'   result <- math_agent$run("Calculate 2 + 2", model = "openai:gpt-4o")
#'
#'   # Create an agent with skills
#'   stock_agent <- create_agent(
#'     name = "StockAnalyst",
#'     description = "Stock analysis agent",
#'     skills = "auto"
#'   )
#' }
#' }
create_agent <- function(name,
                         description,
                         system_prompt = NULL,
                         tools = NULL,
                         skills = NULL,
                         model = NULL,
                         capability_models = NULL) {
  Agent$new(
    name = name,
    description = description,
    system_prompt = system_prompt,
    tools = tools,
    skills = skills,
    model = model,
    capability_models = capability_models
  )
}

# Null-coalescing operator (if not already defined)
if (!exists("%||%")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}
