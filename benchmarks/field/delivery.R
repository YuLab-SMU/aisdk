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
                                 "to regenerate both files in the project directory.")))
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
