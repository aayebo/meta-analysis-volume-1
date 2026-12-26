s <- read.csv("chapter-06-studies.csv")
s$yi <- with(s,log(a*d/(b*c)))
s$vi <- with(s,1/a+1/b+1/c+1/d)
w <- 1/s$vi
mu <- weighted.mean(s$yi,w)
se <- sqrt(1/sum(w))
print(exp(mu+c(0,-1.96,1.96)*se))
