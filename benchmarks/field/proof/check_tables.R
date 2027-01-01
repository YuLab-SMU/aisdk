# A separate implementation of each estimand. Never call the scoring code.
compute <- function(key, d) {
  do.call(rbind, lapply(split(d,d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      overlap = {
        z <- na.omit(z)
        n <- nrow(z)
        sqrt(weighted.mean((log2(z$fold_a)-log2(z$fold_b))^2,1/pmin(z$a_rank,z$b_rank)))
      },
      influence = {
        if(n<3) return(NULL)
        pooled <- function(u) 100*weighted.mean(u$hits/u$annotated,u$annotated)
        max(abs(vapply(seq_len(n),function(i) pooled(z[-i,]),0)-pooled(z)))
      },
      directions = {
        u <- xtabs(up~contrast+db,z)
        a <- u/(u+xtabs(down~contrast+db,z))
        g <- abs(a[,1]-a[,2])
        n <- sum(is.finite(g))
        100*mean(g[is.finite(g)])
      },
      universe = {
        a <- merge(subset(z,side==1),subset(z,side==2),by="term")
        n <- nrow(a)
        100*weighted.mean(abs(1-a$size.x/a$size.y),a$size.y)
      },
      scales = {
        ratio <- with(subset(z,first>0 & second>0),second/first)
        n <- length(ratio)
        if(n<2) return(NULL)
        200*median(abs(1-2/(1+ratio)))
      },
      frontier = {
        b <- aggregate(hits~p,z,max)
        b <- b[order(b$p),]
        prev <- c(NA,head(cummax(b$hits),-1))[match(z$p,b$p)]
        n <- sum(!is.na(prev))
        mean(100*pmax(0, prev-z$hits)/prev,na.rm=TRUE)
      },
      recapture = {
        u <- unique(z)
        n <- nrow(u)
        100*mean(vapply(split(u$gene,u$layer),function(x) {
          m <- outer(x,x,"==")
          mean(m[upper.tri(m)])
        },0))
      },
      precision = {
        weighted.mean(abs(z$hits/z$members-z$printed)/.001,z$members)
      },
      turnover = {
        w <- xtabs(abs(score)~term+study,z)
        n <- nrow(w)
        d <- prop.table(w,2)
        100*(1-sum(pmin(d[,1],d[,2])))
      },
      burden = {
        pct <- 100*z$hits/z$size
        abs(sum(pct*(1/n-z$size/sum(z$size))))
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
