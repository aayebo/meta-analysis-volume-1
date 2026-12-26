dat <- read.csv("chapter-10-studies.csv")
nu <- with(dat,nT+nC-2)
sp <- with(dat,sqrt(((nT-1)*sdT^2+(nC-1)*sdC^2)/nu))
d <- with(dat,(meanT-meanC)/sp)
J <- exp(lgamma(nu/2)-0.5*log(nu/2)-lgamma((nu-1)/2))
g <- J*d
v <- with(dat,1/nT+1/nC+g^2/(2*(nT+nC)))
mu <- weighted.mean(g,1/v); se <- sqrt(1/sum(1/v))
print(c(g=mu,lower=mu-1.96*se,upper=mu+1.96*se))
if(requireNamespace("metafor",quietly=TRUE)) {
 e <- metafor::escalc(measure="SMD",m1i=meanT,sd1i=sdT,n1i=nT,m2i=meanC,sd2i=sdC,n2i=nC,data=dat,vtype="LS")
 print(e)
 fit <- metafor::rma.uni(yi=g,vi=v,method="FE")
 print(fit); metafor::forest(fit,slab=dat$study)
}
