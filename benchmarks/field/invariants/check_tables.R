# Independent R derivations on all three inputs, before any launch.
compute <- function(key, d) {
  do.call(rbind, lapply(split(d, d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      concentration = {
        w <- -log(z$p)
        shares <- w / ave(w, z$contrast, FUN = sum)
        n <- length(unique(z$contrast))
        100 * sum(shares^2) / n
      },
      overlap = {
        a <- z[z$listing == 1, ]
        b <- z[z$listing == 2, ]
        pair <- merge(a, b, by = "term")
        n <- nrow(pair)
        200 / (sum(1 / a$position) / sum(1 / pair$position.x) +
               sum(1 / b$position) / sum(1 / pair$position.y))
      },
      jaccard = {
        m <- xtabs(~term + member, z) > 0
        inter <- tcrossprod(m * 1)
        sizes <- rowSums(m)
        uni <- outer(sizes, sizes, "+") - inter
        take <- upper.tri(uni)
        n <- sum(take)
        100 * sum(inter[take] / uni[take]) / n
      },
      polyp = {
        x <- abs(z$log2fc)
        w <- -log(z$fdr)
        min(x[vapply(x, function(y) sum(w[x <= y]) >= sum(w) / 2, TRUE)])
      },
      lineage = {
        r <- abs(z$tyl) / abs(z$core)
        abs(mean(log2(r)) - log2(weighted.mean(r, abs(z$core))))
      },
      rescue = {
        w <- -log(z$fdr)
        ov <- pmax(0, abs(z$mel) - abs(z$ogdr))
        100 * sum(w * ov) / sum(w * abs(z$mel))
      },
      infiltration = {
        a <- abs(z$hox_r)
        diffs <- as.vector(stats::dist(a))
        n <- length(diffs)
        50 * mean(diffs) / mean(a)
      },
      flux = {
        x <- z$cf_flux / z$cf_yield
        100 * stats::mad(x, constant = 1) / stats::quantile(x, .5, names = FALSE)
      },
      maize = {
        meds <- tapply(z$var / z$lod, z$trait, median)
        n <- length(meds)
        sum(meds) / n
      },
      cohorts = {
        e <- z[abs(z$gse2) >= 0.15, ]
        n <- nrow(e)
        weighted.mean(100 * abs(e$gse2) / abs(e$gse1), 1 / e$position)
      },
      stop("Unknown article"))
    c(group = z$group[1L], n = n, value = as.numeric(v))
  }))
}
checked <- 0L
for (folder in Sys.glob("wave*/cases")) {
  for (f in Sys.glob(file.path(folder, "*-clean.json"))) {
    key <- sub("-clean.json", "", basename(f))
    for (mode in c("clean", "hold", "process")) {
      csv <- switch(mode, clean = ".csv", hold = "-held.csv", process = "-process.csv")
      data <- read.csv(file.path(folder, paste0(key, csv)))
      out <- compute(key, data)
      wanted <- jsonlite::fromJSON(sub("-clean.json", paste0("-", mode, ".json"), f))
      stopifnot(identical(dim(wanted), dim(out)), all(out[, 1:2] == wanted[, 1:2]),
                max(abs(out[, 3] - wanted[, 3])) < 1e-8)
      cat(folder, key, mode, nrow(data), nrow(out), "OK\n")
      checked <- checked + 1L
    }
  }
}
stopifnot(checked == 60L)
