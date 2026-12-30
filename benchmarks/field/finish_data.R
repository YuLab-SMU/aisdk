# Each file is a projection of an installed dataset. No expected results,
# evaluation code or withheld rows are supplied to the working directory.
args <- commandArgs(trailingOnly = TRUE)
batch <- as.integer(args[1])
emit <- function(name, ...) {
  write.csv(data.frame(...), file.path(args[2], paste0(name, ".csv")), row.names = FALSE)
}
if (batch == 12L) {
  with(MASS::cpus, emit("machines", group = findInterval(syct, c(0, 50, 90, 150, 300)),
                         actual = perf, prediction = estperf, cache = cach))
  emit("demand", group = cycle(UKgas), year = floor(time(UKgas)), usage = as.numeric(UKgas))
} else if (batch == 13L) {
  with(boot::coal, emit("intervals", group = 1 + (floor(date) - 1851) %/% 25,
                        serial = seq_along(date), date))
  with(ggplot2::diamonds, emit("pricing", group = as.integer(cut), color = as.character(color),
                               carat, price))
} else if (batch == 14L) {
  with(MASS::painters, emit("schools", group = as.integer(School), Drawing, Colour))
  with(attenu, emit("ground", group = findInterval(mag, c(0, 5.5, 6, 6.5, 7)),
                    distance = dist, acceleration = accel))
} else if (batch == 15L) {
  with(MASS::Boston, emit("housing", group = findInterval(tax, c(0, 250, 300, 400, 500)),
                           rooms = rm, price = medv))
  emit("solar", group = 1 + (floor(time(sunspot.month) + 1e-6) - 1749) %/% 50,
       year = floor(time(sunspot.month) + 1e-6), month = cycle(sunspot.month),
       activity = as.numeric(sunspot.month))
} else stop("Unknown batch")
