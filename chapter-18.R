d <- read.csv('chapter-18-studies.csv')
for (rho in c(0,.01,.05,.10)) {
 d$de <- 1+(d$m-1)*rho
 d$vi <- d$se_naive^2*d$de
 d$sei <- sqrt(d$vi)
 w <- 1/d$vi
 mu <- weighted.mean(d$yi,w); se <- sqrt(1/sum(w))
 print(c(ICC=rho,mu=mu,SE=se,lower=mu-1.96*se,upper=mu+1.96*se))
 if(rho==.05) write.csv(d[c('study','yi','sei')],'chapter-18-jasp.csv',row.names=FALSE)
}
