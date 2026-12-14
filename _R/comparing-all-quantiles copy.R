# http://www.nicebread.de/comparing-all-quantiles-of-two-distributions-simultaneously/

# Comparing all quantiles of two distributions simultaneously
# April 13, 2012

set.seed(1234)
RT1 <- rnorm(100, 350, 52)
RT2 <- c(rnorm(85, 375, 55), rnorm(15, 220, 25))
plot(density(RT1), xlim = c(100, 600))
lines(density(RT2), col = 2)

# A naïve (but common) approach would be to compare both distributions with a t test:
t.test(RT1, RT2)

# You can use the function as soon as you install the latest version of the WRS package following this installation instruction.
# http://www.nicebread.de/installation-of-wrs-package-wilcox-robust-statistics/
# first: install dependent packages
install.packages(c("MASS", "akima", "robustbase"))

# second: install suggested packages
install.packages(c("cobs", "robust", "mgcv", "scatterplot3d", "quantreg", "rrcov", "lars", "pwr", "trimcluster", "parallel", "mc2d", "psych", "Rfit"))

# third: install an additional package which provides some C functions
install.packages("devtools")
library("devtools")
install_github("mrxiaohe/WRScpp")

# Error in curl::curl_fetch_disk(url, x$path, handle = handle) : 
# Couldn't connect to server
# Need to try outside of JD Firewall?

# fourth: install WRS
install_github("nicebread/WRS", subdir="pkg")

# Error in curl::curl_fetch_disk(url, x$path, handle = handle) : 
#  Couldn't connect to server
# Need to try outside of JD Firewall?

#library(WRS)
#qcomhd(RT1, RT2, q = seq(0.1, 0.9, by = 0.1))

# installed WRS2 from RStudio
# WRS2: A Collection of Robust Statistical Methods
# A collection of robust statistical methods based on Wilcox' WRS functions. 
# It implements robust t-tests (independent and dependent samples), robust ANOVA 
# (including between-within subject designs), quantile ANOVA, robust correlation, 
# robust mediation, and nonparametric ANCOVA models based on robust location measures.

library(MASS)
library(WRS2)

str(RT1)
str(RT2)

RT1 <- data.frame(value = RT1, group = "RT1")
RT2 <- data.frame(value = RT2, group = "RT2")
RT  <- rbind(RT1, RT2)

str(RT)

fitqt <- qcomhd(value ~ group, data = RT, q = seq(0.05, 0.95, by = 0.05), nboot = 500)
#fitqt
#fitqt$partable
fitqtdf <- as.data.frame(fitqt$partable)
#str(fitqtdf)
#with(fitqtdf, cbind(q, est1, est2, est1 - est1))
plot(fitqtdf$q, fitqtdf$est1 - fitqtdf$est2, pch = 20, col = "black")
lines(fitqtdf$q, fitqtdf$est1 - fitqtdf$est2, col = "grey")
abline(h = 0, col = "red")
