d <- read.csv("chapter-09-studies.csv")
d$yi <- d$meanT-d$meanC
d$vi <- d$sdT^2/d$nT+d$sdC^2/d$nC
stopifnot(all(d$vi>0))
w <- 1/d$vi
mu <- weighted.mean(d$yi,w)
se <- sqrt(1/sum(w))
print(c(MD=mu,lower=mu-1.96*se,upper=mu+1.96*se))
if(requireNamespace("metafor",quietly=TRUE)) {
 fit <- metafor::rma.uni(yi,vi,data=d,method="FE")
 print(fit)
 metafor::forest(fit,slab=d$study,xlab="Mean difference (mmHg)")
}
