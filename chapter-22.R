d <- read.csv("chapter-22-studies.csv")
for(k in unique(d$Case)){
 x <- subset(d, Case==k); w <- 1/x$vi; mu <- weighted.mean(x$yi,w); se <- sqrt(1/sum(w)); f <- switch(x$Measure[1],RR=exp,OR=exp,HR=exp,r=tanh,identity); print(c(case=k, f(c(mu,mu-1.96*se,mu+1.96*se)))); if(requireNamespace("metafor",quietly=TRUE)) print(metafor::rma(yi,vi,data=x,method="FE"))
}
