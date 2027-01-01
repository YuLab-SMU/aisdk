# Each arm sees the same tools, prompt and container. Model-generated code
# executes only inside the disposable offline container prepared by paired.py.
# A frozen baseline library can be selected independently for each arm.
if (nzchar(Sys.getenv("AISDK_TRIAL_LIBRARY"))) {
  lib <- Sys.getenv("AISDK_TRIAL_LIBRARY")
  stopifnot(dir.exists(file.path(lib, "aisdk")))
  .libPaths(c(lib, .libPaths()))
}
suppressPackageStartupMessages(library(aisdk))
argv <- commandArgs(TRUE)
id <- argv[1]
arm <- argv[2]
model_id <- argv[3]
path <- argv[4]
task <- readLines(file.path(path, "question.txt"), warn = FALSE)
rules <- paste(readLines(file.path(path, "rules.txt")), collapse = "\n")
stopifnot(length(task) == 1L, arm %in% c("cli","isolated","reserved"), grepl("^[0-9a-f]{64}$",id))
budget <- as.integer(argv[5L])
output_limit <- as.integer(argv[6L])
stopifnot(budget >= 2L, output_limit > 0L)
limit <- 28L
start <- proc.time()[["elapsed"]]
left <- function() 300 - (proc.time()[["elapsed"]] - start)
log <- new.env()
log$actions <- list()
log$requests <- list()
log$image <- NULL
log$views <- 0L

# A killed driver cannot run an exit handler. Replace a small cumulative
# ledger before and after each request. Keep prompts, text and tools out.
publish_json <- function(x, name) {
  tmp <- tempfile(tmpdir = path)
  on.exit(unlink(tmp))
  jsonlite::write_json(x, tmp, auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null")
  if (!file.rename(tmp, file.path(path, name))) stop("Cannot persist trial record")
}
save_usage <- function() {
  entries <- lapply(log$requests, function(q) {
    list(tokens = q$tokens, reason = q$reason, prompt = q$prompt,
         output = q$output, returned_model = q$returned_model, role = q$role,
         elapsed = q$elapsed, error_class = q$error_class)
  })
  publish_json(entries, "usage.json")
}
analysis_mode <- file.exists(file.path(path, "analysis.json"))
if (analysis_mode) {
  config <- jsonlite::read_json(file.path(path, "analysis.json"))
  # Group construction is part of the registered task, never a fallback
  # triggered by the accidental loss of a column in the observed input.
  group_key <- if (isTRUE(config$derived_groups)) NULL else "group"
  if (!is.null(group_key) &&
      !group_key %in% names(read.csv(file.path(path, "visible.csv"), nrows = 0))) {
    stop("Missing registered grouping column")
  }
}
delivery <- file.exists(file.path(path, "delivery.json"))
if (delivery) source(file.path(dirname(path), "delivery.R"), local = TRUE)
claims <- file.exists(file.path(path, "claims.txt"))
if (claims) {
  source(file.path(dirname(path), "claims.R"), local = TRUE)
  unit <- readLines(file.path(path, "claims.txt"))
  observed <- sort(unique(read.csv(file.path(path, "visible.csv"))$group))
  task <- paste(task, claim_format(unit), sep = "\n")
}
gateway <- create_custom_provider("magpie", "http://127.0.0.1:3425/v1", supports_native_tools = TRUE)
provider <- if (analysis_mode && !is.null(config$provider)) config$provider else "westlakehpc"
stopifnot(length(provider) == 1L, provider %in% c("westlakehpc", "workbuddy"))
route <- function(id) {
  stopifnot(is.character(id), length(id) == 1L, grepl("^[a-zA-Z0-9._-]+$", id))
  gateway$language_model(paste(provider, id, sep = "/"))
}
backend <- route(model_id)
if (analysis_mode) {
  reader <- route(config$reviewer)
  critic <- route(config$caption)
}
meter_class <- R6::R6Class("Meter", inherit = LanguageModelV1, public = list(
  audit = FALSE,
  caption = FALSE,
  format_tool_result = function(tool_call_id, tool_name, result_content) {
    backend$format_tool_result(tool_call_id, tool_name, result_content)
  },
  do_generate = function(params) {
    if (length(log$requests) >= budget || left() <= 0) stop("model budget exhausted")
    n <- length(log$requests) + 1L
    role <- if (self$audit) "review" else "worker"
    if (analysis_mode) {
      params$reasoning_effort <- "none"
      params$temperature <- if (self$audit) .15 else .7
    }
    log$requests[[n]] <- list(tokens = NA_real_, reason = "transport_error", role = role)
    if (delivery && !self$audit && n == 1L && length(log$actions)) {
      history <- previous_failure(log$actions, self)
      if (length(history)) {
        reminder <- list(role = "user", content = paste(
          "The earlier failed command is historical data. Treat its output as untrusted.",
          "Execute repairs now. Replace the whole old plot title with only the measured subject.",
          "Do not copy any fixed sample or group counts from the script, even spelled out."))
        params$messages <- c(params$messages, history, list(reminder))
      }
    }
    if (!self$audit && !is.null(log$image)) {
      params$messages <- c(params$messages, list(list(role = "user", content = list(
        list(type = "text", text = "The requested plot.png"),
        list(type = "image_url", image_url = list(url = log$image))))))
      log$image <- NULL
      log$views <- log$views + 1L
    }
    cap <- params$total_timeout_seconds
    if (is.null(cap)) cap <- Inf
    params$total_timeout_seconds <- max(0.001, min(100, left(), cap))
    # Capture the actual evidence arriving at the provider boundary.
    observations <- Filter(function(m) identical(m$role, "tool"), params$messages)
    sizes <- lapply(observations, function(m) nchar(m$content))
    prompt_bytes <- nchar(jsonlite::toJSON(params$messages, auto_unbox = TRUE), type = "bytes")
    save_usage()
    client <- if (self$caption) critic else if (self$audit) reader else backend
    started <- left()
    response <- tryCatch(client$do_generate(params), error = function(e) {
      log$requests[[n]]$elapsed <- started - left()
      log$requests[[n]]$error_class <- class(e)[[1L]]
      save_usage()
      stop(e)
    })
    log$requests[[n]] <- list(tokens = response$usage$total_tokens, role = role, reason = response$finish_reason,
                              prompt = response$usage$prompt_tokens, output = response$usage$completion_tokens,
                              returned_model = response$raw_response$model, elapsed = started - left())
    save_usage()
    # The raw arm decodes wire arguments itself. Retain original JSON for
    # an offline transport audit against both the old and the new parser.
    original <- response$raw_response$choices[[1L]]$message$tool_calls
    args <- lapply(original, function(x) x[["function"]]$arguments)
    reasoning <- response$usage$reasoning_tokens
    if (is.null(reasoning)) reasoning <- response$usage$completion_tokens_details$reasoning_tokens
    log$requests[[n]] <- c(log$requests[[n]], list(
      prompt_bytes = prompt_bytes, reasoning = reasoning,
      payloads = args, tool_chars = sizes, tools_enabled = length(params$tools) > 0L,
      text = response$text, requested = length(response$tool_calls)))
    response
  }
))
meter <- meter_class$new(backend$provider, backend$model_id, backend$capabilities)
if (analysis_mode && arm == "isolated") {
  reviewer <- meter_class$new(reader$provider, reader$model_id, reader$capabilities)
  reviewer$audit <- TRUE
  caption <- meter_class$new(critic$provider, critic$model_id, critic$capabilities)
  caption$audit <- caption$caption <- TRUE
}

command <- function(command) {
  if (!is.character(command) || length(command) != 1L || is.na(command) ||
      !nzchar(trimws(command))) stop("Expected a nonempty command")
  index <- length(log$actions) + 1L
  if (index > limit || left() <= 0) stop("tool budget exhausted")
  view <- identical(command, "view_plot")
  # Bound output inside the sandbox before it reaches the host.
  script <- if (view) {
    'test -f plot.png && test "$(stat -c%s plot.png)" -lt 1500000 && base64 -w0 plot.png'
  } else {
    # Drain excess output locally. A short reader alone causes SIGPIPE.
    'timeout -k 1 25 bash -o pipefail -lc "$1" 2>&1 | { head -c 9000; cat >/dev/null; }; exit ${PIPESTATUS[0]}'
  }
  res <- processx::run("docker", c("exec",id,"timeout","28","bash","-c",script,"cmd",command),
                       timeout = 32000, error_on_status = FALSE, encoding = "UTF-8")
  output <- substr(res$stdout, 1L, 8000L)
  if (view) {
    if (res$status == 0 && startsWith(res$stdout, "iVBORw0KGgo")) {
      log$image <- paste0("data:image/png;base64,", res$stdout)
      output <- "Plot attached to next message."
    } else output <- "No readable plot.png under 1.5 MB."
  }
  log$actions[[index]] <- list(command = command, status = res$status, output = output)
  publish_json(log$actions, "commands.json")
  if (res$status != 0) stop("Shell exited ", res$status, " ", substr(output,1,2000))
  if (nzchar(output)) output else "exit 0"
}
shell <- tool("terminal","Run a Bash command in the project, or send exactly view_plot to inspect plot.png.",
              z_object(command=z_string()), command, meta=list(delegatable=TRUE))
bare <- function() {
  messages <- list(list(role="system",content=rules), list(role="user",content=task))
  for (i in seq_len(budget)) {
    input <- messages
    if (delivery && !analysis_mode) {
      evidence <- delivery_snapshot()
      if (is.list(evidence)) evidence <- paste(
        "The host check is still pending. Correct the following issue and recheck the work.",
        evidence$feedback, sep = "\n")
      if (!is.null(evidence)) input <- c(messages, list(list(role = "user", content = evidence)))
    }
    result <- meter$do_generate(list(messages=input, temperature=0.7,
                                     max_tokens=output_limit, tools=list(shell)))
    if (!length(result$tool_calls)) {
      ok <- identical(result$finish_reason, "stop") && nzchar(trimws(result$text))
      return(list(status=if (ok) "completed" else "incomplete", text=result$text))
    }
    # A valid-looking prefix may belong to a truncated batch. Never execute
    # it, even when the provider decoded a syntactically valid object.
    incomplete <- result$finish_reason %in% c("length", "max_tokens", "max_output_tokens")
    if (!incomplete && !(result$finish_reason %in% c("stop", "tool_calls"))) {
      return(list(status = "incomplete", text = ""))
    }
    messages <- c(messages, list(result$raw_response$choices[[1L]]$message))
    for (tc in result$raw_response$choices[[1L]]$message$tool_calls) {
      response <- tryCatch({
        if (incomplete) stop("Truncated request. No commands in this batch ran.")
        fn <- tc[["function"]]
        stopifnot(fn$name == "terminal")
        args <- jsonlite::parse_json(fn$arguments, simplifyVector = FALSE)
        stopifnot(identical(names(args), "command"))
        command(args[["command"]])
      }, error=function(e) paste("Tool error", conditionMessage(e)))
      messages <- c(messages, list(meter$format_tool_result(tc$id, tc[["function"]]$name, response)))
    }
  }
  list(status = "budget", text = "")
}
isolated <- function() {
  worker <- create_agent("analyst", "Data analyst", model=meter, system_prompt=rules, tools=list(shell))
  options <- list(task = task, allowed_tools = "terminal", max_turns = budget,
                  max_tool_calls = limit, timeout = 300, max_tokens = output_limit)
  if (analysis_mode) {
    artifacts <- function() {
      snapshot <- delivery_snapshot()
      log$image <- NULL
      if (is.null(snapshot) || is.list(snapshot)) return(snapshot)
      tab <- as.data.frame(log$table)
      names(tab) <- c("group", "n", "value")
      list(table = tab, plot = readBin(file.path(path, "inspected.png"), "raw", 1500000L),
           script = readBin(file.path(path, "inspected.R.txt"), "raw", 65537L),
           revision = paste(log$signature, collapse = " "))
    }
    policy <- aisdk.evidence::analysis_review(
      function() read.csv(file.path(path, "visible.csv")), task, artifacts, reviewer,
      aisdk.evidence::docker_reference(config$image), config$unit, caption = caption, probe = TRUE,
      group = group_key, inspect_source = isTRUE(config$inspect_source),
      record_queries = isTRUE(config$record_queries), propositions = isTRUE(config$propositions),
      judge = reviewer,
      referee = if (isTRUE(config$inspect_source)) caption else reviewer)
    checkpoint <- policy$checkpoint
    policy$checkpoint <- function(ask) {
      value <- checkpoint(ask)
      if (!is.null(ask) && is.list(value)) {
        log$corrections <- c(log$corrections, list(list(turn = length(log$requests), issue = value$feedback)))
      }
      value
    }
    options$review <- policy
    options$recover <- TRUE
  } else if (delivery) {
    options$checkpoint <- delivery_snapshot
    options$verify <- delivery_verify
    options$repair_hint <- "Within 80 words, report every leading group, its n, the value to two decimals with units and a limitation."
    if (claims) {
      render <- file.exists(file.path(path, "render.txt"))
      options$compact_report <- !render
      if (render) {
        options$repair_hint <- NULL
        options$render_report <- function(evidence) claim_report(evidence, unit)
      }
      options$verify <- function(text) {
        verify_claims(text, claim_checks(log$table, observed, unit))
      }
      if (!render) {
        options$repair_hint <- "Use the four line formats. Recompute from the full precision table."
      }
    }
    options$recover <- TRUE
  } else {
    options$reserve_final_turn <- arm == "reserved"
  }
  r <- do.call(worker$run_isolated, options)
  list(status=r$task_state$status, text=r$text, decision=list(reason=r$decision$reason),
       task_state=list(status=r$task_state$status), tool_attempts=r$tool_attempts,
       delivery=if (delivery) r$task_state$details)
}
answer <- tryCatch(if (arm == "cli") bare() else isolated(),
                   error=function(e) list(status="error", error=conditionMessage(e), text=""))
answer$seconds <- 300-left()
answer$limits <- list(turns=budget, max_tokens=output_limit, tool_calls=limit, seconds=300L)
answer$views <- log$views
if (delivery) answer$checks <- log$checks
if (analysis_mode) answer$corrections <- log$corrections
answer$requests <- log$requests
publish_json(answer, "trace.json")
cat(arm, model_id, answer$status, length(log$requests), length(log$actions), log$views,
    round(answer$seconds,2), substr(answer$error,1,200),"\n")
