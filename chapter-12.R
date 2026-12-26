d <- read.csv('chapter-12-studies.csv')
d$yi <- atanh(d$r); d$vi <- 1/(d$n-3)
w <- 1/d$vi; mu <- weighted.mean(d$yi,w)
print(tanh(mu+c(-1,0,1)*1.96/sqrt(sum(w))))
if(requireNamespace('metafor',quietly=TRUE)) {
 fit <- metafor::rma(yi,vi,data=d,method='FE')
 print(predict(fit,transf=tanh)); metafor::forest(fit,atransf=tanh,refline=0)
}
