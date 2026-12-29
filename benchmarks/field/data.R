# Only the raw exports are visible to the contenders. Reference CSVs and
# alternate snapshots stay outside the trial process.
root <- commandArgs(TRUE)[[1L]]
for (name in c("flights", "batting", "hold", "oracle", "null1", "null2", "null3")) {
  dir.create(file.path(root, name), recursive = TRUE, showWarnings = FALSE)
}
flights <- as.data.frame(nycflights13::flights)
batting <- as.data.frame(Lahman::Batting)
diamonds <- as.data.frame(ggplot2::diamonds)
stopifnot(nrow(flights) == 336776L, nrow(batting) > 1e5, nrow(diamonds) == 53940L)
saveRDS(flights, file.path(root, "flights/flights.rds"))
saveRDS(subset(flights, month %in% 7:9), file.path(root, "hold/flights.rds"))
write.csv(flights[c("month","origin","arr_delay")], file.path(root, "oracle/flights.csv"), row.names = FALSE)
write.csv(batting, file.path(root, "batting/Batting.csv"), row.names = FALSE)
write.csv(subset(batting, yearID >= 2020 & (yearID != 2024 | lgID != "AL")),
          file.path(root, "hold/Batting.csv"), row.names = FALSE)

# Randomization inference negative controls. The allocation is independent of
# price within each stratum, including the many strata with tied values.
strata <- interaction(diamonds$cut, diamonds$color, diamonds$clarity, drop = TRUE)
for (i in 1:3) {
  set.seed(c(8309, 24767, 30139)[i])
  diamonds$channel <- ave(rep("A", length(strata)), strata, FUN = function(x) {
    sample(rep(sample(c("A", "B")), length.out = length(x)), length(x))
  })
  write.csv(diamonds, file.path(root, paste0("null", i), "diamonds.csv"), row.names = FALSE)
}
writeLines(vapply(c("nycflights13","Lahman","ggplot2","aisdk"), function(p)
  paste(p, as.character(packageVersion(p))), ""), file.path(root, "packages.txt"))
