# Public observations only. Build once before a trial, never from a model run.
root <- commandArgs(TRUE)[1L]
stopifnot(!is.na(root), nzchar(root), !dir.exists(root))
dir.create(root, recursive = TRUE)
dir.create(file.path(root, "hold"))
set.seed(83491L)
emit <- function(name, data, keep) {
  data <- as.data.frame(data)
  selected <- data[keep, , drop = FALSE]
  stopifnot(nrow(selected) >= 100L, nrow(selected) < nrow(data))
  path <- paste0(name, ".csv")
  write.csv(data, file.path(root, path), row.names = FALSE)
  write.csv(selected[sample.int(nrow(selected)), ], file.path(root, "hold", path),
            row.names = FALSE)
}
homes <- ggplot2::txhousing
emit("housing", homes, homes$year < 2014 & homes$month != 11)
storms <- dplyr::storms
emit("storms", storms, storms$year >= 1990 & storms$year <= 2015 & storms$hour != 12)
labor <- ggplot2::economics
emit("labor", labor, labor$date >= as.Date("1983-03-01") & labor$date < as.Date("2010-09-01"))
county <- ggplot2::midwest
emit("counties", county, county$state != "OH" & county$poptotal >= 12000)
cars <- ggplot2::mpg
emit("mileage", cars, cars$cyl != 8 & cars$drv != "r")
writeLines(c(R.version.string, paste("ggplot2", packageVersion("ggplot2")),
             paste("dplyr", packageVersion("dplyr"))), file.path(root, "versions.txt"))
