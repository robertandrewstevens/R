###################################################
### chunk number 1: 
###################################################
#line 12 "case-smallmice.Rnw"
library(lattice)
library(latticeExtra)
library(nlme)
source("printnotsoshort.R")
set.seed(5)


###################################################
### chunk number 2: 
###################################################
#line 19 "case-smallmice.Rnw"
sm <- read.delim("http://rem.ph.ucla.edu/rob/mld/data/tabdelimiteddata/smallmice.txt")
head(sm,10)


###################################################
### chunk number 3: 
###################################################
#line 23 "case-smallmice.Rnw"
plot(xyplot(weight~day, group=id, type="l", data=sm))


###################################################
### chunk number 4: 
###################################################
#line 34 "case-smallmice.Rnw"
ar1 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~1|id), data=sm)
covonly(ar1)


###################################################
### chunk number 5: 
###################################################
#line 40 "case-smallmice.Rnw"
smix <- sm[sample(1:nrow(sm)),]
head(smix)
ar1b <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~1|id), data=smix)
covonly(ar1b)


###################################################
### chunk number 6: 
###################################################
#line 49 "case-smallmice.Rnw"
ar2 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~day|id), data=sm)
covonly(ar2)


###################################################
### chunk number 7: 
###################################################
#line 58 "case-smallmice.Rnw"
ar3 <- gls(weight ~ poly(day, 2), correlation=corCAR1(form=~day|id), data=sm)
covonly(ar3)
ar3b <- gls(weight ~ poly(day, 2), correlation=corCAR1(form=~day|id), data=smix)
covonly(ar3b)


###################################################
### chunk number 8: 
###################################################
#line 67 "case-smallmice.Rnw"
sm$dayF <- factor(sm$day)
head(sm$dayF,9)
sm$dayF <- as.numeric(sm$dayF)
head(sm$dayF,9)
ar4 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~dayF|id), data=sm)
covonly(ar4)


###################################################
### chunk number 9: 
###################################################
#line 78 "case-smallmice.Rnw"
sm$day3 <- (sm$day+1)/3
ar5 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~day3|id), data=sm)
covonly(ar5)


###################################################
### chunk number 10: 
###################################################
#line 84 "case-smallmice.Rnw"
smix$day3 <- (smix$day+1)/3
ar5 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~day3|id), data=smix)
covonly(ar5)


###################################################
### chunk number 11: 
###################################################
#line 93 "case-smallmice.Rnw"
.9560055^3


###################################################
### chunk number 12: 
###################################################
#line 101 "case-smallmice.Rnw"
m0 <- gls(weight ~ poly(day, 2), data=sm)
m1 <- lme(weight ~ poly(day, 2), random=~1|id, data=sm)
m2 <- lme(weight ~ poly(day, 2), random=~day|id, data=sm)
m3 <- lme(weight ~ poly(day, 2), random=~poly(day,2)|id, data=sm)
m.ar1 <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~day3|id), data=sm)
m1.ar1 <- lme(weight ~ poly(day, 2), random=~1|id, correlation=corAR1(form=~day3|id), data=sm)

anova(m0, m1, m2, m3, m.ar1, m1.ar1, test=FALSE)


###################################################
### chunk number 13: 
###################################################
#line 112 "case-smallmice.Rnw"
p <- c(data=xyplot(weight~day, group=id, data=sm, type="l"),
  `no random`=xyplot(fitted(m0)~day, group=id, data=sm, type="l"),
  `Random Int`=xyplot(fitted(m1)~day, group=id, data=sm, type="l"),
  `Random Int/Slope`=xyplot(fitted(m2)~day, group=id, data=sm, type="l"),
  `Random Quadratic`=xyplot(fitted(m3)~day, group=id, data=sm, type="l"))
p <- update(p, as.table=TRUE, scales=list(y="same"))
plot(p)


###################################################
### chunk number 14: 
###################################################
#line 124 "case-smallmice.Rnw"
m.ar1.w <- gls(weight ~ poly(day, 2), correlation=corAR1(form=~day3|id), weights=varIdent(form=~1|day), data=sm)
covonly(m.ar1.w)
anova(m3, m.ar1, m.ar1.w)

m2.ar1 <- lme(weight ~ poly(day, 2), random=~1|id, correlation=corAR1(form=~day3|id), data=sm)
covonly(m2.ar1)

m2.w <- lme(weight ~ poly(day, 2), random=~1|id, weights=varIdent(form=~1|day), data=sm)
covonly(m2.w)


###################################################
### chunk number 15: 
###################################################
#line 137 "case-smallmice.Rnw"
anova(m3, m.ar1.w, m2.ar1, m2.w)


###################################################
### chunk number 16: 
###################################################
#line 149 "case-smallmice.Rnw"
m.uncor <- gls(weight ~ poly(day, 2), correlation=corSymm(form=~1|id), data=sm)
covonly(m.uncor)
m.un<- gls(weight ~ poly(day, 2), correlation=corSymm(form=~1|id), weights=varIdent(form=~1|day), data=sm)
covonly(m.un)


###################################################
### chunk number 17: 
###################################################
#line 156 "case-smallmice.Rnw"
anova(m.ar1.w, m.uncor, m.un)


