# https://raw.githubusercontent.com/mfasiolo/qgam/master/R/qgam.R
# check running script with example provided in 'qgam.R'
# 08/05/16

#library(qgam)
library(mgcv)
library(plyr) # source of "is.formula"?
source("qgam.R")
source("I_utilities.R")
source("tuneLearnFast.R")

library(devtools)
install_github("mfasiolo/qgam")

set.seed(2)
dat <- gamSim(1,n=400,dist="normal",scale=2)
b <- gam(y~s(x0)+s(x1)+s(x2)+s(x3),data=dat)
 
fit <- qgam(y~s(x0)+s(x1)+s(x2)+s(x3), data=dat, err = 0.05, qu = 0.8)
plot(fit, scale = FALSE, pages = 1)  
