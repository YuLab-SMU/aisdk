# Run via python3 benchmarks/run.py [iterations] [output directory].
# The fixture serves only loopback. Neither benchmark calls an AI service.
args <- commandArgs(TRUE)
url <- paste0("http://127.0.0.1:", args[[1]], "/")
iterations <- if (length(args) > 1L) as.integer(args[[2]]) else 11L
stopifnot(is.finite(iterations), iterations > 0)
out_dir <- if (length(args) > 2L) args[[3]] else tempfile("aisdk-bench-")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
options(aisdk.agent_runtime.llm_policy = FALSE)
pkgload::load_all(".", helpers = FALSE, quiet = TRUE)
source("tests/testthat/helper-mock.R")
clock_ms <- function() 1000 * proc.time()[["elapsed"]]
request <- function(id) rawToChar(curl::curl_fetch_memory(paste0(url, id))$content)
current <- exists("tool_get_request", mode = "function")
cases <- list(independent = c("a", "b", "c"), write_barrier = c("a", "b", "write"),
              shared = c("a", "b", "c"), cancel = c("a", "fail", "c"))

measure_http <- function(scenario, workers) {
  options(aisdk.tool_concurrency = workers)
  events <- new.env(parent = emptyenv())
  events$ends <- character()
  ids <- cases[[scenario]]
  if (scenario == "cancel") options(aisdk.tool_concurrency = min(2L, workers))
  tools <- lapply(ids, function(id) {
    force(id)
    if (id == "write") {
      return(tool(id, "Write", function() {
        stopifnot(identical(events$ends, c("a", "b")))
        events$writes <- c(events$writes, "write")
        "write"
      }))
    }
    meta <- list(transport = "http_get", read_only = TRUE, concurrency_safe = TRUE,
                 idempotent = TRUE, resource_id = if (scenario == "shared") "shared" else id,
                 cancel_on_error = TRUE)
    get <- if (current) function() paste0(url, id) else function() request(id)
    tool(id, "Read", get, meta = meta)
  })
  hooks <- create_hooks(on_tool_end = function(t, result) {
    if (!length(events$ends)) events$first <- clock_ms()
    events$ends <- c(events$ends, t$name)
  })
  calls <- lapply(ids, function(id) list(id = id, name = id, arguments = list()))
  m <- MockModel$new(list(list(text = "", tool_calls = calls, finish_reason = "tool_calls"),
                          list(text = "done", finish_reason = "stop")))
  invisible(gc(reset = TRUE))
  start <- clock_ms()
  x <- generate_text(m, "run", tools = tools, hooks = hooks, max_steps = 3L)
  elapsed <- clock_ms() - start
  # Upper bound: sum of high-water marks for R's vector and cons-cell heaps.
  usage <- gc()
  heap <- sum(usage[, ncol(usage)])
  stats <- jsonlite::fromJSON(request("stats"))
  results <- x$all_tool_results
  order <- vapply(results, function(tr) tr$id, "")
  history <- vapply(Filter(function(msg) identical(msg$role, "tool"), x$messages_added),
                    function(msg) msg$tool_call_id, "")
  actual <- c(stats$trace, events$writes)
  expected <- if (scenario == "cancel") ids[1:2] else ids
  statuses <- vapply(results, function(tr) tr$status, "")
  ok <- statuses == "succeeded"
  stopifnot(identical(vapply(results[ok], function(tr) tr$raw_result, ""), ids[ok]))
  stopifnot(identical(order, ids), identical(history, ids), identical(events$ends, expected),
            identical(sort(actual), sort(expected)), stats$active == 0L,
            identical(statuses, if (scenario == "cancel") c("succeeded", "failed", "not_started")
                      else rep("succeeded", length(ids))))
  if (current && workers > 1L && scenario != "shared") stopifnot(stats$peak > 1L)
  if (workers == 1L || scenario == "shared") stopifnot(stats$peak == 1L)
  data.frame(scenario, mode = if (workers > 1L) "concurrent" else "serial",
             first_ms = events$first - start, total_ms = elapsed, heap_mib = heap,
             max_active = stats$peak, order = paste(order, collapse = "/"),
             arrival = paste(actual, collapse = "/"),
             duplicates = sum(duplicated(actual)), unfinished = stats$active,
             not_started = sum(statuses == "not_started"))
}

run_http <- function() {
  selected <- if (current) names(cases) else setdiff(names(cases), "cancel")
  runs <- list()
  for (i in 0:iterations) {
    for (key in selected) {
      widths <- if (!current) 1L else if (i %% 2L == 0L) c(1L, 3L) else c(3L, 1L)
      for (width in widths) {
        sample <- measure_http(key, width)
        if (i) runs[[length(runs) + 1L]] <- cbind(iteration = i, sample)
      }
    }
  }
  raw <- do.call(rbind, runs)
  summary <- do.call(rbind, lapply(split(raw, list(raw$scenario, raw$mode)), function(x) {
    data.frame(scenario = x$scenario[1], mode = x$mode[1], n = nrow(x),
               first_ms = median(x$first_ms), median_ms = median(x$total_ms),
               p95_ms = unname(quantile(x$total_ms, 0.95)), peak_heap_mib = max(x$heap_mib),
               max_active = max(x$max_active), order = x$order[1],
               duplicates = sum(x$duplicates), unfinished = sum(x$unfinished),
               not_started_per_run = mean(x$not_started))
  }))
  write.csv(raw, file.path(out_dir, "http-samples.csv"), row.names = FALSE)
  write.csv(summary, file.path(out_dir, "http.csv"), row.names = FALSE)
  print(summary, row.names = FALSE)
}
if (!current) message("Pre-P2 source detected: measuring the original serial path only.")
if (args[[1]] != "0") run_http()
source("benchmarks/discovery.R")
cat("Outputs in", normalizePath(out_dir), "\n")
