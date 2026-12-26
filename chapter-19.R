d <- read.csv('chapter-19-studies.csv')
y <- log(d$RR); v <- d$SE^2
pool <- function(tau2=0, keep=seq_along(y)) {
 w <- 1/(v[keep]+tau2); m <- sum(w*y[keep])/sum(w); se <- sqrt(1/sum(w))
 list(log_effect=m, SE=se, RR=exp(c(m,m-1.96*se,m+1.96*se)), weights=w/sum(w))
}
print(pool()); print(pool(.04)); print(pool(keep=2:3))
print(sum((y-pool()$log_effect)^2/v))
if(requireNamespace('metafor',quietly=TRUE)) print(metafor::rma(yi=y,vi=v,method='FE'))
