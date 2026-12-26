x <- read.csv('chapter-21-studies.csv')
stopifnot(!anyDuplicated(x$Study), all(is.finite(x$yi)), all(is.finite(x$SE) & x$SE > 0), all(abs(x$vi-x$SE^2)<1e-10))
for (w in list(1/x$vi,1/x$SE)) {
  mu <- weighted.mean(x$yi,w); se <- sqrt(1/sum(w))
  print(c(logRR=mu,SE=se,RR=exp(mu),lower=exp(mu-1.96*se),upper=exp(mu+1.96*se)))
}
# Second output deliberately invalid: SE was treated as variance.
