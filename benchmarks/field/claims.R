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
