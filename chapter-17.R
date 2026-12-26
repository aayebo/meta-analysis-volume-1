d <- read.csv('chapter-17-studies.csv')
d$yi <- log(d$RR); d$vi <- d$SE^2
w <- 1/d$vi
mu <- weighted.mean(d$yi,w); se <- sqrt(1/sum(w))
d$weight_percent <- 100*w/sum(w)
d$lower <- exp(d$yi-1.96*d$SE); d$upper <- exp(d$yi+1.96*d$SE)
print(d); print(exp(c(estimate=mu,lower=mu-1.96*se,upper=mu+1.96*se)))
if(requireNamespace('metafor',quietly=TRUE)) print(metafor::rma(yi,vi,data=d,method='FE'))
