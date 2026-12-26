d <- read.csv("chapter-03-studies.csv")
d$OR <- with(d, a*d/(b*c))
d$RR <- NA_real_
i <- d$design != "case-control"
d$RR[i] <- with(d[i,], (a/(a+b))/(c/(c+d)))
d$SE_log_OR <- with(d, sqrt(1/a+1/b+1/c+1/d))
print(d)
