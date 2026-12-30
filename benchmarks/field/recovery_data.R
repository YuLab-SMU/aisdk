# Host input preparation only. No outcomes or reference summaries enter the worker.
out <- commandArgs(TRUE)[[1L]]
emit <- function(name, group, ...) {
  d <- data.frame(group = as.numeric(group), ..., check.names = FALSE)
  d <- d[!is.na(d$group), , drop = FALSE]
  stopifnot(!anyDuplicated(names(d)), nrow(d) > 8, all(vapply(d, is.numeric, TRUE)))
  write.csv(d, file.path(out, paste0(name, ".csv")), row.names = FALSE)
}
band <- function(x, ...) 1L + findInterval(x, c(...))

with(carData::Salaries, emit("pay", rank, field = as.integer(discipline),
                             category = as.integer(sex), pay = salary))
with(carData::Prestige, emit("jobs", type, training = education, earnings = income, rating = prestige))
with(carData::Davis, emit("paired", sex, measured = weight, reported = repwt))
with(carData::Highway1, emit("routes", htype, length_km = len * 1.609344, rate, volume = adt))
with(carData::Soils, emit("layers", Contour, block = as.integer(Block),
                          depth = as.integer(Depth), density = Dens, calcium = Ca))
with(carData::Pottery, emit("kilns", Site, iron = Fe, magnesium = Mg, sodium = Na))
with(carData::Ornstein, emit("boards", nation, industry = as.integer(sector), assets, links = interlocks))
with(carData::Moore, emit("partners", fcategory, side = as.integer(partner.status), conformity, score = fscore))
with(nlme::Spruce, emit("trees", plot, tree = as.integer(Tree), day = days, size = logSize))
with(nlme::Earthquake, emit("shocks", band(Richter, 6, 6.6, 7.1), event = as.integer(Quake),
                             distance, signal = accel))
with(nlme::Fatigue, emit("paths", band(as.integer(Path), 6, 11, 16),
                          path = as.integer(Path), cycle = cycles, response = relLength))
with(nlme::Pixel, emit("sides", as.integer(as.character(Dog)), day, side = as.integer(Side), intensity = pixel))
with(nlme::Alfalfa, emit("cuts", Variety, block = as.integer(Block), period = as.integer(Date), output = Yield))
with(lattice::barley, emit("grain", site, variety = as.integer(variety), season = as.numeric(as.character(year)), output = yield))
with(lattice::ethanol, emit("fuel", 10 * C, ratio = E, emission = NOx))
with(lattice::singer, emit("voices", voice.part, height))
with(MASS::fgl, emit("glass", type, index = RI, sodium = Na, silicon = Si, iron = Fe))
with(MASS::hills, emit("races", band(climb, 1000, 2000, 3500), distance = dist, climb, minutes = time))
with(MASS::gilgais, emit("transects", band(pH00, 6.5, 7.5, 8.5), shallow = e00, middle = e30, deep = e80))
with(MASS::quine, emit("absence", Age, stream = as.integer(Lrn), category = as.integer(Sex), days = Days))
with(MASS::motors, emit("motors", temp, active = cens, time))
with(boot::brambles, emit("patches", age, x, y))
with(boot::nuclear, emit("construction", band(date, 68.2, 69, 70), capacity = cap, cost, delay = t2))
with(carData::States, emit("schoolscores", region, math = SATM, verbal = SATV, population = pop, participation = percent))
with(carData::Angell, emit("cities", region, mobility, diversity = hetero, rating = moral))
with(boot::cane, emit("blocks", block, code = as.numeric(as.character(var)), count = n, hits = r, level = x))
with(MASS::Skye, emit("minerals", band(A, 20, 26, 40), a = A, f = F, m = M))
