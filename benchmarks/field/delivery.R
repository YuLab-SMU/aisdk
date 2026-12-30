# This host check is identical across arms and only uses visible work.
# Never source a worker script or read encoded R objects from the sandbox.
delivery_snapshot <- function() {
  if (!length(log$actions)) return(NULL)
  probe <- paste(
    'for f in input.csv analysis.R result.csv plot.png; do',
    'test -s "$f" && test -f "$f" && test ! -L "$f" &&',
    'test "$(stat -c%s "$f")" -le 16000000 || exit 1; done;',
    'sha256sum input.csv analysis.R result.csv plot.png'
  )
  out <- processx::run("docker", c("exec", id, "timeout", "4", "bash", "-ec", probe),
                       error_on_status = FALSE, timeout = 7000)
  if (out$status != 0) return(NULL)
  hashes <- substr(strsplit(trimws(out$stdout), "\n")[[1]], 1L, 64L)
  if (length(hashes) != 4L || !all(grepl("^[0-9a-f]{64}$", hashes)) ||
      hashes[1] != readLines(file.path(path, "input.sha256"), warn = FALSE)) return(NULL)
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
    return(paste("Visible outputs reproduced. Check the chart and the calculations.",
                 paste("Distinct input groups before filtering:", paste(observed, collapse = " ")),
                 "Submitted rows in group,n,value order:", jsonlite::toJSON(log$table, digits = NA),
                 "Revision:", paste(hashes[-1], collapse = " "), sep = "\n"))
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
