dat <- read.csv("chapter-11-studies.csv")
calc <- function(rT,rC) {
 v <- with(dat,(sdPreT^2+sdPostT^2-2*rT*sdPreT*sdPostT)/nT+(sdPreC^2+sdPostC^2-2*rC*sdPreC*sdPostC)/nC)
 y <- with(dat,postT-preT-postC+preC)
 m <- weighted.mean(y,1/v); se <- sqrt(1/sum(1/v))
 c(estimate=m,se=se,lower=m-1.96*se,upper=m+1.96*se)
}
print(calc(dat$rT,dat$rC))
print(sapply(c(.3,.6,.9),function(r) calc(r,r)))
