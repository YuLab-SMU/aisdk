# Use unmodified observations, retaining missing readings and repeated keys.
root <- commandArgs(TRUE)[1L]
stopifnot(!is.na(root), nzchar(root), !dir.exists(root))
dir.create(file.path(root, "hold"), recursive = TRUE)
set.seed(17517)
emit <- function(name, data, keep) {
  stopifnot(sum(keep, na.rm = TRUE) > 100L, sum(keep, na.rm = TRUE) < nrow(data))
  target <- paste0(name, ".csv")
  write.csv(data, file.path(root, target), row.names = FALSE)
  write.csv(data[sample(which(keep)), , drop = FALSE],
            file.path(root, "hold", target), row.names = FALSE)
}

suite <- commandArgs(TRUE)[2L]
if (is.na(suite) || suite == "initial") {
  weather <- as.data.frame(nycflights13::weather)[c("origin","year","month","day","hour","temp")]
  emit("weather", weather, with(weather, month >= 3 & month <= 11 &
    !(origin == "LGA" & day %% 5 == 0 & hour < 10)))
  survey <- carData::GSSvocab[c("year","ageGroup","vocab")]
  survey$year <- as.integer(as.character(survey$year))
  emit("survey", survey, with(survey, year >= 1990 & year <= 2014 &
    !(ageGroup == "60+" & seq_along(year) %% 3 == 0)))
  quakes <- datasets::quakes
  emit("quakes", quakes, with(quakes, long >= 176 & lat > -26))
  writeLines(c(R.version.string, paste("nycflights13", packageVersion("nycflights13")),
               paste("carData", packageVersion("carData"))), file.path(root, "versions.txt"))
} else if (suite == "refresh") {
  evaluations <- as.data.frame(lme4::InstEval)[c("s", "d", "dept", "service", "y")]
  emit("ratings", evaluations, as.integer(as.character(evaluations$s)) %% 4 != 1)

  market <- as.data.frame(as.matrix(datasets::EuStockMarkets))
  market$day <- seq_len(nrow(market))
  emit("markets", market, with(market, day >= 110 & day %% 51 != 0))

  weights <- as.data.frame(datasets::ChickWeight)
  emit("growth", weights, with(weights, !(Time == 20 & as.integer(as.character(Chick)) %% 3 == 0)))
  writeLines(c(R.version.string, paste("lme4", packageVersion("lme4"))), file.path(root, "versions.txt"))
} else stop("Unknown suite")
