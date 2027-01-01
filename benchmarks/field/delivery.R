# A resumed worker can lack the earlier tool transcript. Summarise the
# host's frozen input and use a fixed diagnostic from the last failed
# command. Never copy sandbox text, cell values or commands into feedback.
partial_hint <- function() {
  note <- "Work in the current directory. Replace and run the complete script now. Rewrite the plot title from scratch. Use only the subject and no counts, even if the task mentions a sample size. Remove stale counts in words too."
  input <- file.path(path, "visible.csv")
  schema <- if (file.exists(input)) tryCatch({
    d <- read.csv(input, nrows = 100L, check.names = FALSE)
    if (ncol(d) <= 16L && all(grepl("^[a-z][a-z0-9_]{0,23}$", names(d)))) {
      paste("input.csv sample types:", paste(names(d), vapply(d, typeof, ""), sep = ":", collapse = ", "))
    }
  }, error = function(e) NULL)
  failed <- Filter(function(a) isTRUE(a$status != 0L), log$actions)
  if (length(failed) && isTRUE(grepl("non-numeric argument", failed[[length(failed)]]$output, fixed = TRUE))) {
    note <- paste(note, "Last error: non-numeric argument. Check types after combining text and numbers;",
                  "build data frames with separate numeric columns before arithmetic or plotting.")
  }
  paste(c(note, schema), collapse = " ")
}

# This host check is identical across arms and only uses visible work.
# Never source a worker script or read encoded R objects from the sandbox.
delivery_snapshot <- function() {
  if (!length(log$actions)) return(NULL)
  # A failed run may leave a script and only one output. Report the
  # missing file without passing any partial result to the verifier.
  probe <- paste(
    'missing=""; for f in input.csv analysis.R result.csv plot.png; do',
    'test ! -L "$f" || exit 1;',
    'if test -e "$f"; then',
    'test -f "$f" && test "$(stat -c%s "$f")" -le 16000000 || exit 1; fi;',
    'if ! test -s "$f"; then',
    'case "$f" in input.csv|analysis.R) exit 1;; esac;',
    'test -z "$missing" || exit 1; missing="$f"; fi; done;',
    'if test -n "$missing"; then sha256sum input.csv; echo "$missing";',
    'else sha256sum input.csv analysis.R result.csv plot.png; fi'
  )
  out <- processx::run("docker", c("exec", id, "timeout", "4", "bash", "-ec", probe),
                       error_on_status = FALSE, timeout = 7000)
  if (out$status != 0) return(NULL)
  lines <- strsplit(trimws(out$stdout), "\n")[[1L]]
  hashes <- substr(lines, 1L, 64L)
  source_hash <- readLines(file.path(path, "input.sha256"), warn = FALSE)
  if (!length(lines) || !identical(hashes[1L], source_hash)) return(NULL)
  if (length(lines) == 2L && lines[2L] %in% c("result.csv", "plot.png")) {
    return(list(feedback = paste(lines[2L], "is missing or empty. Fix and rerun analysis.R",
                                 "to regenerate both files in the project directory.", partial_hint())))
  }
  if (length(hashes) != 4L || !all(grepl("^[0-9a-f]{64}$", hashes))) return(NULL)
  if (!identical(hashes, log$signature)) {
    checker <- file.path(dirname(path), "delivery_gate.py")
    stopifnot(file.exists(checker))
    result <- processx::run("python3", c("-B", checker, path, id, hashes[-1]), timeout = 65000)
    checked <- jsonlite::fromJSON(result$stdout)
    log$table <- checked$table
    log$feedback <- checked$feedback
    log$preview <- isTRUE(checked$preview) || !is.null(log$table)
    log$signature <- hashes
    log$checks <- c(log$checks, list(list(turn = length(log$requests), hashes = hashes,
                                         accepted = !is.null(log$table), feedback = log$feedback)))
  }
  if (!log$preview) return(list(feedback = log$feedback))
  png <- file.path(path, "inspected.png")
  encoded <- jsonlite::base64_enc(readBin(png, "raw", 1500000L))
  log$image <- paste0("data:image/png;base64,", gsub("[[:space:]]", "", encoded))
  if (!is.null(log$feedback)) return(list(feedback = log$feedback))
  if (claims) {
    return(claim_snapshot(log$table, observed, hashes[-1]))
  }
  paste("The script reproduced this table and chart from input.csv in a fresh container.",
        "Numerical correctness and interpretation still require review. group, n, value:",
        jsonlite::toJSON(log$table, digits = NA), "Revision:", paste(hashes[-1], collapse = " "),
        sep = "\n")
}

# Check the conclusion against the submitted table, never against the oracle.
delivery_verify <- function(text) {
  if (is.null(log$table) || length(strsplit(trimws(text), "[[:space:]]+")[[1]]) > 80L) return(FALSE)
  top <- log$table[log$table[, 3] == max(log$table[, 3]), , drop = FALSE]
  text <- gsub("(?<=[0-9]),(?=[0-9]{3}([^0-9]|$))", "", text, perl = TRUE)
  numbers <- as.numeric(regmatches(text, gregexpr("[0-9]+(\\.[0-9]+)?", text))[[1]])
  all(top[, 1:2] %in% numbers) && any(abs(numbers - top[1, 3]) <= 0.00501)
}

# Restore the most recent failed command and observation from a trusted
# host ledger on the first resumed worker call. No command is executed.
# Keep tool output in its original role, away from reviewers and policies.
previous_failure <- function(actions, model) {
  failed <- Filter(function(x) isTRUE(x$status != 0L), actions)
  if (!length(failed)) return(list())
  last <- failed[[length(failed)]]
  valid <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  if (!valid(last$command) || !valid(last$output) || nchar(last$command) > 8000L) return(list())
  id <- "saved_failure"
  call <- list(id = id, type = "function", "function" = list(name = "terminal",
    arguments = as.character(jsonlite::toJSON(list(command = last$command), auto_unbox = TRUE))))
  list(list(role = "assistant", content = NULL, tool_calls = list(call)),
       model$format_tool_result(id, "terminal", paste("Earlier exit", as.integer(last$status),
                                                     substr(last$output, 1L, 2000L))))
}
