# Deterministic routing fixture. "Hit" means the requested schema/skill was
# exposed and actually invoked. It does not measure a live model's judgment.
catalog <- function(n) {
  root <- tempfile("aisdk-catalog-")
  dir.create(root)
  tools <- lapply(seq_len(n), function(i) {
    key <- sprintf("%03d", i)
    path <- file.path(root, key)
    dir.create(path)
    writeLines(c("---", paste0("name: guide-", key),
                 paste0("description: Field manual for station", key,
                        " with local records, rainfall units and seasonal adjustment rules."),
                 "---", paste0("verified-guide-", key)), file.path(path, "SKILL.md"))
    tool(paste0("lookup_", key),
         paste0("Find the observations for station", key,
                ". Return the original measurement, collection time and quality flags."),
         z_object(year = z_integer("Four digit year of the requested observation.")),
         function(year) paste0("verified-lookup-", key), meta = list(defer = TRUE))
  })
  list(n = n, tools = tools, skills = SkillRegistry$new(root), root = root)
}

measure_catalog <- function(fixture, scenario, enabled) {
  options(aisdk.tool_discovery = enabled)
  skill <- startsWith(scenario, "skill")
  key <- sprintf("%03d", fixture$n)
  name <- paste0(if (skill) "guide-" else "lookup_", key)
  prompt <- if (endsWith(scenario, "named")) paste("Use", name) else "Process my assigned site"
  seen <- new.env(parent = emptyenv())
  seen$searches <- 0L
  seen$success <- FALSE
  # Exact selection if exposed. Otherwise the scripted client knows which
  # catalog query to make. A final answer requires a real tool result.
  reply <- function(params) {
    names <- vapply(params$tools, function(t) t$name, "")
    system <- if (params$messages[[1L]]$role == "system") params$messages[[1L]]$content else ""
    results <- Filter(function(m) m$role == "tool", params$messages)
    last <- if (length(results)) tail(results, 1L)[[1L]]$content else ""
    hit <- if (skill) {
      "load_skill" %in% names && grepl(name, paste(system, last), fixed = TRUE)
    } else name %in% names
    if (is.null(seen$first)) seen$first <- hit
    call <- NULL
    if (grepl(paste0("verified-", gsub("_", "-", name)), last, fixed = TRUE)) {
      seen$success <- TRUE
    } else if (hit) {
      call <- list(id = "target", name = if (skill) "load_skill" else name,
                   arguments = if (skill) list(skill_name = name) else list(year = 2025L))
    } else if ("tool_search" %in% names && !seen$searches) {
      seen$searches <- seen$searches + 1L
      call <- list(id = "search", name = "tool_search", arguments = list(query = name))
    }
    list(text = if (seen$success) "verified" else if (is.null(call)) "missing" else "",
         finish_reason = if (is.null(call)) "stop" else "tool_calls",
         tool_calls = if (!is.null(call)) list(call))
  }
  model <- MockModel$new(rep(list(reply), 3L))
  model$model_id <- "gpt-4o"
  start <- clock_ms()
  x <- generate_text(model, prompt, tools = fixture$tools, skills = fixture$skills,
                     max_steps = 4L, context_window = 128000L)
  elapsed <- clock_ms() - start
  requests <- x$task_state$budget$requests
  input <- vapply(requests, function(req) req$estimated_tokens, 0)
  # Include follow-ups, search, and the entire response to each request.
  output <- c(vapply(x$all_tool_calls, function(tc) ceiling(context_tokens(tc)), 0),
              ceiling(context_tokens(x$text)))
  hit <- any(vapply(x$all_tool_calls, function(tc) identical(tc$id, "target"), TRUE))
  success <- isTRUE(seen$success) && identical(x$task_state$status, "completed")
  stopifnot(success, hit, length(input) == length(output), length(input) == 2L + seen$searches)
  cost <- estimate_cost(list(prompt_tokens = sum(input), completion_tokens = sum(output)), "openai:gpt-4o")
  data.frame(n = fixture$n, mode = if (enabled) "discovery" else "full", scenario,
             first_tokens = input[1L], first_hit = seen$first, hit, searches = seen$searches,
             calls = length(input), total_tokens = sum(input + output), estimated_usd = cost,
             success, elapsed_ms = elapsed)
}

run_catalog <- function(n) {
  fixture <- catalog(n)
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  rows <- list()
  for (i in 0:iterations) {
    for (scenario in c("tool_named", "skill_named", "tool_indirect", "skill_indirect")) {
      for (enabled in if (i %% 2L) c(TRUE, FALSE) else c(FALSE, TRUE)) {
        x <- measure_catalog(fixture, scenario, enabled)
        if (i) rows[[length(rows) + 1L]] <- cbind(iteration = i, x)
      }
    }
  }
  do.call(rbind, rows)
}
samples <- do.call(rbind, lapply(c(10L, 50L, 200L), run_catalog))
summary <- do.call(rbind, lapply(split(samples, list(samples$n, samples$mode)), function(x) {
  data.frame(n = x$n[1], mode = x$mode[1], tasks = nrow(x),
             first_tokens = mean(x$first_tokens), first_hit = mean(x$first_hit),
             hit = mean(x$hit), searches = mean(x$searches), calls = mean(x$calls),
             total_tokens = mean(x$total_tokens), estimated_usd = mean(x$estimated_usd),
             success = mean(x$success), median_ms = median(x$elapsed_ms),
             p95_ms = unname(quantile(x$elapsed_ms, 0.95)))
}))
if (current) {
  full <- summary[summary$mode == "full", ]
  reduced <- summary[summary$mode == "discovery", ]
  small <- full$n == 10L
  stopifnot(identical(full$n, reduced$n),
            all(full$first_tokens[small] == reduced$first_tokens[small]),
            all(full$first_tokens[!small] > reduced$first_tokens[!small]),
            all(full$estimated_usd[!small] > reduced$estimated_usd[!small]),
            all(reduced$searches[!small] == 0.5))
}
write.csv(samples, file.path(out_dir, "discovery-samples.csv"), row.names = FALSE)
write.csv(summary, file.path(out_dir, "discovery.csv"), row.names = FALSE)
print(summary, row.names = FALSE)
