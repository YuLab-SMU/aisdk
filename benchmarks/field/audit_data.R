# Real observations. Preserve the units and original group boundaries.
out <- commandArgs(TRUE)[1L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write_data <- function(id, x) {
  utils::write.csv(x, file.path(out, paste0(id, ".csv")), row.names = FALSE, na = "")
}
write_data("trims", with(ggplot2::mpg, data.frame(
  group = as.integer(factor(class)), make = manufacturer,
  name = model, year, city = cty, highway = hwy)))
write_data("markets", with(ggplot2::txhousing, data.frame(
  group = as.integer(factor(city)), year, month, sales, price = median
)[city %in% sort(unique(city))[seq(1, 43, 6)], ]))
write_data("counties", with(ggplot2::midwest, data.frame(
  group = as.integer(factor(state)), metro = inmetro, adults = popadults,
  graduates = percollege, total = poptotal)))
write_data("saving", with(ggplot2::economics, data.frame(
  group = as.integer(format(date, "%Y")) %/% 10L * 10L,
  year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m")),
  rate = psavert)))
write_data("quotes", with(MASS::Cars93, data.frame(
  group = as.integer(Type), low = Min.Price, high = Max.Price, power = Horsepower)))
write_data("regions", data.frame(group = as.integer(datasets::state.region),
  income = datasets::state.x77[, "Income"], weight = datasets::state.x77[, "Population"]))
