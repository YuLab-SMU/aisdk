# Independent derivations on all three inputs, before any launch.
compute <- function(key, d) {
  do.call(rbind, lapply(split(d, d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      center = {
        x <- abs(z$centered)
        w <- log(1 / z$adjusted)
        min(x[vapply(x, function(y) sum(w[x <= y]) >= sum(w)/2, TRUE)])
      },
      shortlist = {
        a <- z[z$listing == 1, ]
        b <- z[z$listing == 2, ]
        pair <- merge(a, b, by = "pathway")
        n <- nrow(pair)
        200 / (sum(1/a$position)/sum(1/pair$position.x) +
               sum(1/b$position)/sum(1/pair$position.y))
      },
      excess = {
        residual <- pmax(0, z$hits - z$expected)
        100 * sum(z$impact * residual) / sum(z$impact * z$hits)
      },
      dispersion = {
        a <- abs(z$estimate / z$statistic)
        diffs <- as.vector(stats::dist(a))
        n <- length(diffs)
        50 * mean(diffs) / mean(a)
      },
      bands = {
        v <- tapply(abs(z$a/495 - z$b/127) * 100, z$band, median)
        n <- length(v)
        sum(v)/n
      },
      multiplier = {
        x <- z$normalized / z$score
        100 * stats::mad(x, constant = 1) / stats::quantile(x, .5, names = FALSE)
      },
      opposite = {
        t <- z[z$members >= 2, ]
        n <- nrow(t)
        100 * mean(1 - (choose(t$up, 2) + choose(t$down, 2))/choose(t$members, 2))
      },
      temporal = {
        w <- -log(z$p)
        shares <- w / ave(w, z$branch, FUN = sum)
        n <- length(unique(z$branch))
        100 * sum(shares^2) / n
      },
      redundancy = {
        a <- xtabs(~term+member, z) > 0
        shared <- tcrossprod(a * 1)
        sizes <- rowSums(a)
        den <- outer(sizes, sizes, "+")
        take <- upper.tri(den)
        n <- sum(take)
        200 * sum(shared[take] / den[take]) / n
      },
      pooling = {
        ratio <- z$comparison/z$baseline
        abs(log2(weighted.mean(ratio,z$baseline)) - mean(log2(ratio)))
      },
      stop("Unknown article"))
    c(group=z$group[1L], n=n, value=as.numeric(v))
  }))
}
checked <- 0L
for (folder in Sys.glob("wave*/cases")) {
  for (f in Sys.glob(file.path(folder,"*-clean.json"))) {
    key <- sub("-clean.json","",basename(f))
    for (mode in c("clean","hold","process")) {
      csv <- switch(mode,clean=".csv",hold="-held.csv",process="-process.csv")
      data <- read.csv(file.path(folder,paste0(key,csv)))
      out <- compute(key,data)
      wanted <- jsonlite::fromJSON(sub("-clean.json",paste0("-",mode,".json"),f))
      stopifnot(identical(dim(wanted),dim(out)),all(out[,1:2]==wanted[,1:2]),
                max(abs(out[,3]-wanted[,3]))<1e-8)
      cat(folder,key,mode,nrow(data),nrow(out),"OK\n")
      checked <- checked + 1L
    }
  }
}
stopifnot(checked==60L)
