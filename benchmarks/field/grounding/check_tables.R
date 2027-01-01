# A separate implementation of each estimand. Never call the scoring code.
compute <- function(key, d) {
  do.call(rbind, lapply(split(d,d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      discordance = {
        ord <- order(z$printed)
        i <- which(upper.tri(matrix(0,n,n)), arr.ind=TRUE)
        p <- z$printed[ord]
        x <- z$nes[ord]
        use <- i[p[i[,1]] < p[i[,2]], , drop=FALSE]
        n <- nrow(use)
        50 * mean(1 + sign(x[use[,1]] - x[use[,2]]))
      },
      balance = {
        w <- -log(z$fdr) * abs(z$nes)
        100*mean(tapply(seq_len(n),z$side,function(ix) weighted.mean(z$nes[ix]>0,w[ix])))
      },
      rankspread = {
        x <- unique(z)
        stopifnot(!anyDuplicated(x$term))
        n <- nrow(x)
        ranks <- log2(as.matrix(x[c("weighted","ora","dose")]))
        weighted.mean(apply(ranks, 1, function(v) diff(range(v))), x$hits / x$size)
      },
      residual = {
        ratios <- 2^z$baseline * 2^z$follow
        n <- sum(is.finite(ratios))
        median(abs(log2(ratios)), na.rm=TRUE)
      },
      consensus = {
        y <- subset(z, is.finite(adult) & is.finite(fetal))
        n <- nrow(y)
        delta <- abs(y$adult-y$fetal)
        w <- y$hits/y$total
        min(Filter(function(x) 2*sum(w[delta<=x]) >= sum(w)-1e-12, delta))
      },
      winter = {
        x <- subset(z, adj < .05)
        n <- nrow(x)
        freq <- table(d$locus[d$adj<.05])
        100 * weighted.mean(freq[as.character(x$locus)] > 1, abs(x$change))
      },
      opposition = {
        pairs <- merge(z,d[d$group != z$group[1],],by=c("namespace","pathway"))
        n <- nrow(pairs)
        s <- sum(pairs$direction.x * pairs$direction.y == 1)
        (2*s+1)/(2*(n-s)+1)
      },
      movement = sqrt(sum((rank(-z$genes) - rank(z$adj))^2)/n),
      crosswalk = {
        m <- table(z$term,z$gene) > 0
        a <- m[unique(as.character(z$term[z$source==1])),,drop=FALSE]
        b <- m[unique(as.character(z$term[z$source==2])),,drop=FALSE]
        n <- nrow(a)
        common <- a %*% t(b)
        union <- outer(rowSums(a),rowSums(b),"+")-common
        100 * mean(apply(common/union,1,max))
      },
      pressure = {
        a <- z$genes[z$direction>0]
        b <- z$genes[z$direction<0]
        n <- length(a)
        50*(1+median(rowMeans(sign(outer(a,b,"-")))))
      },
      stop("Unknown study"))
    c(group=z$group[1],n=n,value=as.numeric(v))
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
