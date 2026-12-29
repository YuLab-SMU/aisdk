# Run in a fresh R process per library. Never execute tool contents.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
traces <- list.files(args[1L], "trace[.]json$", full.names = TRUE, recursive = TRUE)
stopifnot(length(traces) > 0L)
decode <- getFromNamespace("parse_tool_arguments", "aisdk")
rows <- list()
for (path in traces) {
  trial <- basename(dirname(dirname(path)))
  phase <- basename(dirname(path))
  calls <- jsonlite::read_json(path, simplifyVector = FALSE)$requests
  for (i in seq_along(calls)) {
    raw <- calls[[i]]$payloads
    for (j in seq_along(raw)) {
      obj <- tryCatch(jsonlite::parse_json(raw[[j]], simplifyVector = FALSE),
                      error = function(e) NULL)
      valid <- is.list(obj) && !is.null(obj$command)
      same <- if (valid) identical(obj, decode(raw[[j]])) else NA
      rows[[length(rows) + 1L]] <- data.frame(trial, phase, turn = i, call = j, valid, same)
    }
  }
}
out <- do.call(rbind, rows)
stopifnot(nrow(out) > 0L)
print(table(out$valid, out$same, useNA = "ifany"))
write.csv(out, args[2L], row.names = FALSE)
