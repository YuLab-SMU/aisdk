# A second implementation from projected numeric records only.
compute <- function(key, d) {
  ix <- table(unique(d[c("term","group")])$term)
  do.call(rbind, lapply(split(d, d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      signed = {
        w <- -log(z$adjusted)
        sqrt(weighted.mean(z$nes^2,w) - weighted.mean(z$nes,w)^2)
      },
      penalty = {
        z <- subset(z, nominal > 0 & fdr > 0); n <- nrow(z)
        10^(weighted.mean(log10(z$fdr),z$size)-weighted.mean(log10(z$nominal),z$size))
      },
      symmetry = {
        m <- outer(z$nes[z$nes > 0],z$nes[z$nes < 0],"+")
        n <- length(m)
        if (!n) return(NULL)
        50*(1+mean(sign(m)))
      },
      ratios = {
        x <- z$hits/z$query_size; y <- z$printed/z$query_size
        mean(abs(1-y/x))*100
      },
      reuse = {
        sets <- strsplit(as.character(z$genes),"|",fixed=TRUE)
        mat <- t(vapply(sets,function(s)unique(unlist(sets)) %in% s,logical(length(unique(unlist(sets))))))
        inter <- tcrossprod(mat)
        total <- outer(rowSums(mat),rowSums(mat),"+")-inter
        a <- (inter/total)[lower.tri(inter)]
        n <- length(a); 100*mean(a)
      },
      periods = {
        if(n<4)return(NULL)
        # Rank the strict bound before the exact value at that bound.
        codes <- 2*match(z$nominal_bound,sort(unique(z$nominal_bound))) - z$below
        mean(abs(rank(z$fdr)-rank(codes)))*100/(n-1)
      },
      turnover = {
        n <- length(unique(z$term))
        if(n<4)return(NULL)
        100*weighted.mean(ix[as.character(z$term)]>1,z$hits)
      },
      leading = {
        k <- vapply(strsplit(as.character(z$genes),"|",fixed=TRUE),function(x)length(unique(x)),1L)
        100*weighted.mean(k/z$size,z$size)
      },
      celltype = {
        if(n<2)return(NULL)
        weighted.mean(z$nes,1/ix[as.character(z$term)])
      },
      background = {
        rest <- z$bg_hits-z$hits
        f <- (z$hits+.5)/(z$query_size-z$hits+.5)
        g <- (rest+.5)/(z$bg_size-z$query_size-rest+.5)
        median(log2(f)-log2(g))
      },stop(key))
    c(z$group[1],n,v)
  }))
}
if (identical(commandArgs(TRUE), "probes")) {
  targets <- Sys.glob("*-*.json")
  stopifnot(length(targets) == 20L)
  for (f in targets) {
    key <- sub("-.*$", "", f)
    out <- compute(key, read.csv(sub("json$", "csv", f)))
    wanted <- jsonlite::fromJSON(f)
    stopifnot(identical(dim(out), dim(wanted)), all(out[, 1:2] == wanted[, 1:2]),
              max(abs(out[, 3] - wanted[, 3])) < 1e-8)
    cat(f, nrow(out), "OK\n")
  }
  quit(status = 0L)
}
n <- 0
for (d in Sys.glob("wave*/cases")) {
  for (f in Sys.glob(file.path(d,"*-clean.json"))) {
    key <- sub("-clean.json","",basename(f))
    for (held in c(FALSE, TRUE)) {
      file <- file.path(d,paste0(key,if(held)"-held.csv" else ".csv"))
      data <- read.csv(file)
      out <- compute(key,data)
      wanted <- jsonlite::fromJSON(if(held)sub("-clean.json","-hold.json",f) else f)
      stopifnot(all(dim(wanted)==dim(out)),all(out[,1:2]==wanted[,1:2]),max(abs(out[,3]-wanted[,3]))<1e-8)
      cat(file,nrow(data),nrow(out),"OK\n"); n <- n+1
    }
  }
}
stopifnot(n==40)
