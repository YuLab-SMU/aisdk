# Opt-in live handoff. Only public aggregate vectors reach WestlakeHPC.
suppressPackageStartupMessages(library(aisdk.orchestration))
exercise <- function() {
  script <- system.file("examples", "westlake-team.R", package = "aisdk.orchestration")
  stopifnot(nzchar(script))
  client <- aisdk.mcp::create_mcp_client(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script), env = c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
    timeout = 75)
  on.exit(client$close())
  delegate <- aisdk.mcp::mcp_delegate_tool(client, "summary", "Summarize a numeric array",
                                           require_checked = TRUE)
  d <- subset(Lahman::Batting, yearID == 2024)
  splits <- split(d, d$playerID)
  players <- Filter(function(p) length(unique(p$teamID)) > 1L && sum(p$AB) >= 250L, splits)
  stopifnot(length(players) == 30L)
  # A change in number, order or multiplicity is a failed transfer.
  step <- function(id) {
    x <- vapply(players, function(p) sum(p[[id]]), 0)
    prompt <- paste("Summarize", jsonlite::toJSON(unname(x)))
    request <- list(task = prompt, request_id = id)
    create_step(id, paste("Check", id), function(...) {
      answer <- delegate$run(request)
      stopifnot(identical(answer, delegate$run(request)))
      answer
    }, max_retries = 0L, validate = function(text) {
      result <- jsonlite::parse_json(text, simplifyVector = TRUE)
      isTRUE(all.equal(as.numeric(result$values), unname(x))) &&
        result$n == length(x) && isTRUE(all.equal(result$mean, mean(x))) &&
        result$median == median(x) && result$min == min(x) && result$max == max(x)
    })
  }
  join <- create_step("pooled", "Pool hits and at-bats", function(task, session, context) {
    total <- function(id) {
      txt <- session$get_memory(paste0("step_", id, "_result"))
      sum(jsonlite::parse_json(txt, simplifyVector = TRUE)$values)
    }
    sprintf("%.12f", total("H") / total("AB"))
  }, depends_on = c("H", "AB"), validate = function(text) {
    eligible <- d[d$playerID %in% names(players), ]
    abs(as.numeric(text) - sum(eligible$H) / sum(eligible$AB)) < 1e-10
  })
  mission <- create_mission("Check pooled batting average", list(step("H"), step("AB"), join))
  mission$run()
  print(mission$step_summary())
  stopifnot(mission$status == "succeeded")
  cat("Eligible", length(players), "pooled", join$result, "\n")
  ambiguous <- list(task = "Summarize both [1,2] and [3,4]", request_id = "ambiguous")
  rejected <- tryCatch({delegate$run(ambiguous); FALSE}, error = function(e) TRUE)
  stopifnot(rejected)
  cat("Ambiguous delegation withheld\n")
}
if (identical(commandArgs(TRUE), "--run")) exercise() else stop("Pass --run to use the gateway")
