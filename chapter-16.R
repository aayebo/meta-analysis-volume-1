x <- read.csv('chapter-16-studies.csv')
w <- 1/x$SE_log^2
mu <- weighted.mean(log(x$RR), w)
s <- sqrt(1/sum(w))
print(exp(c(estimate=mu, lower=mu-1.96*s, upper=mu+1.96*s)))
