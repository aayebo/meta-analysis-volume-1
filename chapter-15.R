a <- 18; c <- 30; nt <- nc <- 200
rr <- (a/nt)/(c/nc); v <- 1/a-1/nt+1/c-1/nc
print(c(RR=rr, logRR=log(rr), SE=sqrt(v)))
print(c(logHR=log(.74), SE=(log(.89)-log(.61))/(2*qnorm(.975))))
print(c(z=atanh(.42), SE=1/sqrt(177)))
sp <- sqrt((119*14^2+114*13^2)/233)
d <- 5/sp; g <- (1-3/(4*233-1))*d
print(c(MD=5, SE=sqrt(14^2/120+13^2/115), d=d,g=g))
