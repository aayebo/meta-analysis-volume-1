s <- read.csv('chapter-13-studies.csv')
w <- 1/s$vi
mu <- weighted.mean(s$beta,w); se <- sqrt(1/sum(w))
print(c(mu=mu, lower=mu-1.96*se, upper=mu+1.96*se))
if(requireNamespace('metafor',quietly=TRUE)) {
 fit <- metafor::rma(yi=beta,vi=vi,data=s,method='FE'); print(fit)
 metafor::forest(fit,slab=s$study,xlab='Adjusted slope')
}
