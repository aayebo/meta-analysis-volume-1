cases <- read.csv('chapter-14-studies.csv')
print(cases)
pT <- 15/500; pC <- 30/500
print(c(RR=pT/pC,RD=pT-pC,OR=(pT/(1-pT))/(pC/(1-pC)),NNT=ceiling(1/(pC-pT))))
