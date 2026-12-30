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

# Keep the additional host-rendered trial distinct from the two model-written rounds.
z <- datasets::sunspot.month
sun <- data.frame(year = floor(as.numeric(time(z)) + 1e-6),
                  month = as.integer(cycle(z)), activity = as.numeric(z))
sun$group <- (sun$year - min(sun$year)) %/% 30 + 1
emit("c", "solar", sun, with(sun, !(year %% 4 == 1 & month == 9)))

runs <- as.data.frame(datasets::morley)
names(runs)[1] <- "group"
emit("c", "runs", runs, with(runs, !(Run %% 4 == 0 & Run > 10 & group != 2)))

geyser <- as.data.frame(datasets::faithful)
geyser$group <- geyser$waiting %/% 5 * 5
emit("c", "geyser", geyser, with(geyser, waiting %% 5 != 4 & eruptions < 4.85))

# Fresh paired validation of the host checkpoint path.
v <- datasets::UKgas
gas <- data.frame(year = floor(as.numeric(time(v))), quarter = as.integer(cycle(v)),
                  consumption = as.numeric(v))
gas$group <- (gas$year - min(gas$year)) %/% 4 + 1
emit("d", "gas", gas, with(gas, !(year %% 4 == 2 & quarter == 2)))
