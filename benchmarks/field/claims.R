# A controlled executive summary derived from a worker's *own* table.
# Only observed group keys are read from the public input by the host.
claim_checks <- function(table, observed, unit) {
  stopifnot(is.matrix(table), ncol(table) == 3L, nrow(table) >= 2L, all(is.finite(table)),
            !anyDuplicated(table[,1]), all(table[,1] %in% observed))
  ranks <- order(-table[,3], table[,1])
  a <- table[ranks[1],]
  b <- table[ranks[2],]
  small <- table[order(table[,2], table[,1])[1],]
  list(
    peak = sprintf("Group %d leads at %.2f %s (n=%d).", a[1], a[3], unit, a[2]),
    gap = sprintf("Group %d trails by %.2f %s.", b[1], a[3] - b[3], unit),
    scope = sprintf("%d of %d observed groups qualify.", nrow(table), length(unique(observed))),
    limit = sprintf("Support is thinnest in group %d (n=%d).", small[1], small[2])
  )
}

claim_format <- function(unit) {
  paste(
    "Return exactly four lines as below, replacing capital variables with numbers.",
    "G leads, H is runner-up, S has minimum n. Break ties by smaller numeric group.",
    "V and D use two decimals. D is the difference computed before rounding.",
    "K counts qualifying groups and M counts distinct groups in input before any filter.",
    "Use plain integers for keys and counts, no thousands separators. No other text.",
    sprintf("[peak] Group G leads at V %s (n=N).", unit),
    sprintf("[gap] Group H trails by D %s.", unit),
    "[scope] K of M observed groups qualify.",
    "[limit] Support is thinnest in group S (n=L).", sep = "\n")
}

# Render from the textual checkpoint only. The independent claim_checks()
# verifier uses the native replay table and original input keys. Neither
# function can inspect the scoring data.
claim_report <- function(evidence, unit) {
  lines <- strsplit(evidence, "\n", fixed = TRUE)[[1L]]
  read_value <- function(prefix) {
    s <- lines[startsWith(lines, prefix)]
    stopifnot(length(s) == 1L)
    trimws(substring(s, nchar(prefix) + 1L))
  }
  keys <- strsplit(read_value("Distinct input groups before filtering:"), " ", fixed = TRUE)[[1L]]
  x <- jsonlite::fromJSON(read_value("Submitted rows in group,n,value order:"))
  stopifnot(is.matrix(x), ncol(x) == 3L, nrow(x) >= 2L)
  x <- x[order(x[,1]), , drop = FALSE]
  first <- which.max(x[,3])
  rest <- x[-first, , drop = FALSE]
  runner <- rest[which.max(rest[,3]),]
  least <- which.min(x[,2])
  paste(sprintf("[peak] Group %d leads at %.2f %s (n=%d).",
                x[first,1], x[first,3], unit, x[first,2]),
        sprintf("[gap] Group %d trails by %.2f %s.", runner[1], x[first,3]-runner[3], unit),
        sprintf("[scope] %d of %d observed groups qualify.", nrow(x), length(keys)),
        sprintf("[limit] Support is thinnest in group %d (n=%d).", x[least,1], x[least,2]),
        sep = "\n")
}
