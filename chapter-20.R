d <- read.csv('chapter-20-studies.csv')
w <- 1/d$vi
mu <- weighted.mean(d$yi,w)
se <- sqrt(1/sum(w))
rr <- exp(mu+c(0,-1.96,1.96)*se)
print(rr)
print(100*(rr-1))
if(requireNamespace('metafor',quietly=TRUE)) {
 m <- metafor::rma(yi=yi,vi=vi,data=d,method='FE')
 print(m)
 metafor::forest(m,slab=d$Study,atransf=exp,refline=0,xlab='Risk ratio')
}
