# Offline contract check. Use the actual preview producer, including its
# line boundaries. The data here are controls, never part of a field score.
source("claims.R")
x <- rbind(c(7, 4, 2.25), c(1, 6, 1.5), c(3, 4, 2.25))
observed <- c(1, 2, 3, 7)
snapshot <- claim_snapshot(x, observed, rep(strrep("a", 64), 3))
stopifnot(identical(strsplit(snapshot, "\n", fixed = TRUE)[[1L]][4L],
                    as.character(jsonlite::toJSON(x, digits = NA))))
report <- claim_report(snapshot, "units")
rules <- claim_checks(x, observed, "units")
stopifnot(isTRUE(aisdk::verify_claims(report, rules)))
stopifnot(grepl("Group 3 leads", report, fixed = TRUE))
changed <- x
changed[3,2] <- changed[3,2] + 1L
stopifnot(!isTRUE(aisdk::verify_claims(report, claim_checks(changed, observed, "units"))))
for (invalid in c("", sub("order:\n", "order: ", snapshot, fixed = TRUE),
                  sub("Revision:", "Other:", snapshot, fixed = TRUE))) {
  stopifnot(inherits(try(claim_report(invalid, "units"), silent = TRUE), "try-error"))
}
cat("Snapshot round trip, ties, changed counts and invalid boundaries checked.\n")
