# Independently check the registered tables from CSV files only. No generated programs.
truth <- function(k,d){
 if("feature"%in%names(d)){
   x <- as.matrix(d[,-1])
   stopifnot(all(x>=0),all(is.finite(x)),ncol(x)==8)
   sums <- colSums(x)
   rate <- t(1e6*t(x)/sums)
   l <- log2(1+rate)
   hit <- rate >= 1
   keep <- rowSums(hit) >= 4
   pack <- function(n,v) cbind(1:8,n,v)
   if(k=="concentration"){
     v <- apply(x,2,function(col){
       a <- sort(col[col>0],decreasing=TRUE)
       100*sum(head(a,ceiling(length(a)/100)))/sum(a)
     })
     return(pack(colSums(x>0),v))
   }
   if(k=="filtering")return(pack(sum(keep),sapply(1:8,function(i) 100*mean(rowSums(hit[keep,-i])<4))))
   if(k=="scaling"){
     a <- x[rowSums(x==0)==0,]
     scale8 <- function(z) z/prod(z)^(1/8)
     ratios <- apply(a/exp(rowMeans(log(a))),2,median)
     return(pack(nrow(a),100*abs((scale8(ratios)-scale8(sums))/scale8(sums))))
   }
   if(k=="agreement"){
     return(do.call(rbind,lapply(1:8,function(i){
       idx <- if(i<=4)1:4 else 5:8
       rows <- rowSums(hit[,idx])>=3
       dif <- l[rows,i]-apply(l[rows,setdiff(idx,i)],1,median)
       c(i,sum(rows),quantile(abs(dif),.9,type=7))
     })))
   }
   if(k=="leverage"){
     scores <- prcomp(t(l[keep,]),center=TRUE,scale.=FALSE)$x[,1]
     return(pack(sum(keep),100*scores^2/sum(scores^2)))
   }
   if(k=="influence"){
     z <- l[rowSums(hit[,1:4])>=3 & rowSums(hit[,5:8])>=3,]
     contrast <- function(i)rowMeans(z[,setdiff(1:4,i)])-rowMeans(z[,setdiff(5:8,i)])
     full <- contrast(0)
     return(pack(nrow(z),sapply(1:8,function(i)sqrt(mean((contrast(i)-full)^2)))))
   }
 }
 if(k=="orphans"){
   g <- aggregate(d$transcript,list(gene=d$gene),length)
   g$found <- d$annotated[match(g$gene,d$gene)]
   band <- cut(g$x,breaks=c(0,1,2,5,10,Inf),labels=FALSE)
   return(do.call(rbind,lapply(sort(unique(band)),function(i){
      a <- g$found[band==i]
      if(length(a)>=100)c(i,length(a),100*mean(a==0))
   })))
 }
 if(k=="identifier")d$bad <- is.na(d$entrez)|duplicated(d$entrez)|duplicated(d$entrez,fromLast=TRUE)
 do.call(rbind,lapply(split(d,d$group),function(z){
   n <- length(unique(z$gene))
   if(n<1000)return(NULL)
   value <- switch(k,identifier=mean(z$bad),
       join=sum(head(sort(table(z$gene),decreasing=TRUE),ceiling(n/20)))/nrow(z),
       discordance=length(unique(z$gene[z$annotation!=z$symbol]))/n)
   c(z$group[1],n,100*value)
 }))
}
count <- 0
for(path in sort(Sys.glob("wave*/cases/*-clean.json"))){
 base <- sub("-clean.json$","",path)
 task <- basename(base)
 for(hold in c(FALSE,TRUE)){
   d <- read.csv(paste0(base,if(hold)"-held.csv"else".csv"))
   chk <- unname(truth(task,d))
   ref <- jsonlite::fromJSON(paste0(base,if(hold)"-hold.json"else"-clean.json"))
   stopifnot(identical(dim(chk),dim(ref)), all(chk[,1:2]==ref[,1:2]), all(is.finite(chk)),max(abs(chk[,3]-ref[,3]))<1e-8)
   cat(base,hold,nrow(d),nrow(ref),"OK\n");count<-count+1
 }
}
stopifnot(count==40)
