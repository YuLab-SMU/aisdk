# Compare two installed versions in fresh R sessions. No provider calls.
suppressPackageStartupMessages(library(aisdk.orchestration))
model <- aisdk::create_custom_provider("local", "http://127.0.0.1:3425/v1")$language_model("unused")
probe <- function(kind) {
  record <- new.env()
  record$count <- 0L
  work <- function(...) {
    record$count <- record$count + 1L
    "ran"
  }
  steps <- switch(kind,
    cycle = list(create_step("prepare", "prepare", work, depends_on = "publish"),
                 create_step("publish", "publish", work, depends_on = "prepare")),
    missing = list(create_step("publish", "publish", work, depends_on = "prepare")))
  mission <- create_mission("unattended batch", steps = steps, model = model)
  err <- tryCatch({ mission$run(); "" }, error = conditionMessage)
  data.frame(kind, executions = record$count, mission = mission$status,
             steps = paste(mission$step_summary(), collapse = "+"), error = err)
}
out <- do.call(rbind, lapply(c("cycle", "missing"), probe))
print(out)
write.csv(out, commandArgs(TRUE)[1L], row.names = FALSE)
