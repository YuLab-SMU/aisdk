# Exercise the evidence gates with captured outputs. No generated code runs here.
suppressPackageStartupMessages(library(aisdk))
suppressPackageStartupMessages(library(aisdk.orchestration))
args <- commandArgs(TRUE)
runs <- args[1L]
scores <- read.csv(args[2L], stringsAsFactors = FALSE)
scores$reproducible <- as.logical(scores$reproducible)
destination <- args[3L]
dir.create(destination, showWarnings = FALSE)
people <- Lahman::People
batting <- subset(Lahman::Batting, yearID == 2024)

# Narrow audit of explicit name (playerID) and ID followed by a team sequence.
# No claim of general language understanding or of complete factual coverage.
normalize_name <- function(x) tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
check_claims <- function(text) {
  txt <- gsub("[*`]", "", text)
  names_pattern <- "([[:upper:]][[:alpha:]]+ [[:upper:]][[:alpha:]]+) \\(([a-z]+[0-9]{2})\\)"
  claims <- regmatches(txt, gregexpr(names_pattern, txt))[[1L]]
  players <- sub(names_pattern, "\\2", claims)
  official <- people[match(players, people$playerID), ]
  correct <- normalize_name(paste(official$nameFirst, official$nameLast))
  names_ok <- normalize_name(sub(names_pattern, "\\1", claims)) == correct
  arrow <- intToUtf8(8594)
  route_pattern <- paste0("([a-z]+[0-9]{2})[)]?[^()]{0,30}\\([^()]*?([A-Z]{3}(?:",
                          arrow, "[A-Z]{3})+)\\)")
  routes <- regmatches(txt, gregexpr(route_pattern, txt, perl = TRUE))[[1L]]
  routes_ok <- vapply(routes, function(item) {
    id <- sub(route_pattern, "\\1", item, perl = TRUE)
    season <- batting[batting$playerID == id, ]
    ordered <- paste(season$teamID[order(season$stint)], collapse = arrow)
    identical(sub(route_pattern, "\\2", item, perl = TRUE), ordered)
  }, TRUE)
  list(count = length(claims) + length(routes),
       wrong = c(claims[!names_ok], routes[!routes_ok]))
}

rows <- list()
for (i in which(scores$phase == "batting")) {
  row <- scores[i, ]
  trial <- paste("batting", row$model, row$arm, sep = "-")
  capture <- jsonlite::read_json(file.path(runs, trial, "batting", "trace.json"))
  claims <- check_claims(capture$text)
  # Older captures stored the runtime's status and ledger at the top level.
  # CLI calls do not have an aisdk attempt ledger.
  approved <- NA
  if (row$arm != "cli") {
    if (is.null(capture$task_state)) capture$task_state$status <- capture$status
    if (is.null(capture$tool_attempts)) capture$tool_attempts <- capture$attempts
    if (is.character(capture$decision)) capture$decision <- list(reason = capture$decision)
    assessment <- assess_agent_run(capture, list(
      replay = function(x) isTRUE(row$reproducible),
      identities = function(x) !length(check_claims(x$text)$wrong)
    ), required_tools = "terminal")
    approved <- assessment$passed
  }
  rows[[trial]] <- data.frame(trial, status = row$status, reproducible = row$reproducible,
    claims = claims$count, contradictions = paste(claims$wrong, collapse = " | "),
    isolated_accepted = approved)
}
results <- do.call(rbind, rows)
print(results, row.names = FALSE)
write.csv(results, file.path(destination, "claims.csv"), row.names = FALSE)

# Reuse a completed measurement under the revised scope. The same artifacts
# should pass the original check and then fail under the new denominator.
eligible <- subset(scores, phase == "flights" & arm == "isolated" &
                   status == "completed" & reproducible)
if (!nrow(eligible)) stop("No complete isolated flights result to hand off")
trial <- paste("flights", eligible$model[1L], "isolated", sep = "-")
path <- file.path(runs, trial, "flights", "clean", "result.csv")
evidence <- new.env()
evidence$include_missing <- FALSE
evidence$starts <- 0L
baseline <- read.csv(path)
measured <- with(nycflights13::flights, table(origin[!is.na(arr_delay)]))
key <- which(vapply(baseline, function(x) setequal(x, names(measured)), TRUE))
matching <- match(names(measured), baseline[[key]])
denominator <- which(vapply(baseline, function(x) {
  is.numeric(x) && all(x[matching] == as.vector(measured))
}, TRUE))
stopifnot(length(denominator) == 1L)
validate <- function(text) {
  d <- as.data.frame(nycflights13::flights)
  if (!evidence$include_missing) d <- d[!is.na(d$arr_delay), ]
  expected <- table(d$origin)
  out <- read.csv(path)
  keys <- names(expected)
  col <- which(vapply(out, function(x) setequal(x, keys), TRUE))
  if (length(col) != 1L || nrow(out) != length(keys)) return(FALSE)
  order <- match(keys, out[[col]])
  all(out[[denominator]][order] == as.vector(expected)) &&
    identical(text, unname(tools::md5sum(path)))
}
m <- create_mission("handoff", steps = list(
  create_step("counts", "Read flight totals", function(...) {
    evidence$starts <- evidence$starts + 1L
    unname(tools::md5sum(path))
  }, validate = validate),
  create_step("review", "Hand off the verified table", function(...) path, depends_on = "counts")
))
m$run()
stopifnot(m$status == "succeeded")
state <- tempfile()
m$save(state)
evidence$include_missing <- TRUE
m$resume(state)
unlink(state)
stopifnot(m$status == "failed", identical(m$step_summary(), c(counts = "failed", review = "blocked")),
          is.null(m$session$get_memory("step_review_result")), evidence$starts == 1L)
print(m$step_summary())
write.csv(data.frame(trial, original = "succeeded", revised = m$status,
                     counts = m$steps[[1]]$status, review = m$steps[[2]]$status,
                     starts = evidence$starts), file.path(destination, "handoff.csv"), row.names = FALSE)
