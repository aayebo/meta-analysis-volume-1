d <- read.csv("chapter-07-studies.csv")
d$pT <- d$events_t/d$n_t
d$pC <- d$events_c/d$n_c
d$RD <- d$pT-d$pC
d$v <- d$pT*(1-d$pT)/d$n_t+d$pC*(1-d$pC)/d$n_c
stopifnot(all(d$v>0))
d$SE <- sqrt(d$v)
w <- 1/d$v
mu <- sum(w*d$RD)/sum(w)
print(c(RD=mu, lower=mu-1.96/sqrt(sum(w)), upper=mu+1.96/sqrt(sum(w))))
write.csv(d,"chapter-07-jasp.csv",row.names=FALSE)
if(requireNamespace("metafor",quietly=TRUE)) {
 fit <- metafor::rma.uni(yi=RD,vi=v,data=d,method="FE")
 print(fit)
 metafor::forest(fit,slab=d$study,xlab="Risk difference")
}
