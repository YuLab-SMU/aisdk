# Two disjoint suites of real observations. The model sees the raw group
# variable, never the screening result or the shuffled replacement data.
out <- commandArgs(TRUE)[1L]
stopifnot(!dir.exists(out))
set.seed(81289)
emit <- function(suite, name, d, keep) {
  dest <- file.path(out, suite)
  dir.create(file.path(dest, "hold"), recursive = TRUE, showWarnings = FALSE)
  stopifnot(is.numeric(d$group), !anyNA(d$group), !anyNA(keep), any(keep), !all(keep))
  csv <- paste0(name, ".csv")
  write.csv(d, file.path(dest, csv), row.names = FALSE)
  write.csv(d[sample(which(keep)), ], file.path(dest, "hold", csv), row.names = FALSE)
}
speeds <- as.data.frame(boot::amis)
names(speeds)[names(speeds) == "pair"] <- "group"
emit("a", "speed", speeds, with(speeds, !(group %% 4 == 0 & speed >= 37 & warning == 1)))

schools <- as.data.frame(nlme::MathAchieve)[c("School","SES","MathAch")]
schools$group <- as.integer(as.character(schools$School)) %/% 1000
emit("a", "school", schools, with(schools, SES > -1.2 & group != 4))

grid <- as.data.frame(ggplot2::seals)
grid$group <- floor(grid$lat / 2) * 2
emit("a", "grid", grid, with(grid, long < -128 & !(floor(long) %% 7 == 0 & lat > 41)))

wafer <- as.data.frame(nlme::Wafer)
wafer$group <- as.integer(as.character(wafer$Wafer))
wafer$Wafer <- NULL
emit("b", "wafer", wafer, with(wafer, !(as.integer(as.character(Site)) == 4 &
  group %% 2 == 1 & voltage == 1.6)))

pay <- carData::SLID[c("wages","age","education")]
pay$group <- (pay$age %/% 10) * 10
emit("b", "pay", pay, with(pay, age >= 20 & age < 67 &
  (is.na(education) | education >= 9)))

air <- datasets::airquality[c("Month","Day","Ozone","Wind")]
names(air)[1] <- "group"
emit("b", "ozone", air, with(air, !(Day %% 7 == 1 & group != 9)))
writeLines(c(R.version.string, vapply(c("nlme","carData","boot","ggplot2"),function(p)
  paste(p,packageVersion(p)),"")), file.path(out,"versions.txt"))
