# A separate implementation of each estimand. Never call the scoring code.
compute <- function(key, d) {
  do.call(rbind, lapply(split(d,d$group), function(z) {
    n <- nrow(z)
    v <- switch(key,
      validation = {
        n <- length(unique(z$top))
        sum(abs(z$cv-z$prediction)/ave(z$top,z$top,FUN=length))*100/n
      },
      pairing = {
        x <- merge(subset(z,day==20),subset(z,day==28),by="cell")
        n <- nrow(x)
        if(n < 2) return(NULL)
        sqrt(crossprod(x$nes.x-x$nes.y)[1]/n)
      },
      stability = {
        series <- split(z,z$series)
        n <- length(series)
        mean(vapply(series,function(y)weighted.mean(abs(y$original-y$boot),y$size),0))
      },
      panels = {
        z <- subset(z,dr+hdr>0)
        f <- tapply(abs(z$dr-z$hdr),z$term,mean)
        n <- length(f)
        if(!n) return(NULL)
        mean(f)*100
      },
      concentration = {
        sets <- lapply(strsplit(as.character(z$members),"|",fixed=TRUE),unique)
        m <- sapply(unique(unlist(sets)),function(g)vapply(sets,function(x)g %in% x,TRUE))
        if(is.null(dim(m))) m <- matrix(m,nrow=n)
        100*sum(colMeans(m/rowSums(m))^2)
      },
      duration = {
        sets <- Filter(function(t)nrow(t)>=3,split(z,z$term))
        n <- length(sets)
        if(!n) return(NULL)
        median(vapply(sets,function(t) {
          t <- t[order(t$day),]
          w <- diff(t$day)
          weighted.mean(-log10(t$printed),c(0,w)+c(w,0))
        },0))
      },
      exclusive = {
        count <- tapply(d$group,d$system,function(g)length(unique(g)))
        k <- count[as.character(z$system)]==1
        n <- sum(k)
        if(!n) return(NULL)
        100*weighted.mean(z$overlap[k]/z$size[k],z$size[k])
      },
      jumps = {
        i <- order(z$position)
        n <- length(i)-1
        if(!n) return(NULL)
        dx <- diff(z$position[i])
        100*weighted.mean(abs(diff(z$running[i])/dx),dx)
      },
      rounding = {
        lo <- pmax(z$accessions,(200*z$accessions) %/% (2*z$hundredths+1)+1)
        hi <- (200*z$accessions) %/% (2*z$hundredths-1)
        mean(pmax(hi-lo+1,0))
      },
      cutoff = {
        keep <- rank(z$adjusted,ties.method="min") <= ceiling(n/3)
        n <- sum(keep)
        100*median((z$hits/z$total)[keep])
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
