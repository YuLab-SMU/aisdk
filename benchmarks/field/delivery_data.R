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
