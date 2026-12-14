#####
#####
#
#   Lecture 15, Loess smoothing
# 
#####
#####

#
#   Load lattice package and read data on
#   1992 voter turnout
#

library(lattice)

Turnout <- read.table(file.choose(), header = T)

summary(Turnout)

row.names(Turnout) <- Turnout$state

#
#   Plot turnout versus high school graduation rate
#

plot(turnout ~ hsgrad, data=Turnout,
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

#
#   Create loess object-- note specification
#   of loess fitting parameters
#

smooth1 <- loess(turnout ~ hsgrad, data=Turnout,
   span = .65, family = "symmetric",
   degree = 1)

#
#   Create sequence of values for X variable
#   and loess fitted values for the sequence
#
   
grad.vals <- seq(65, 85, 1)
yhats <- predict(smooth1, grad.vals)

grad.vals
yhats

#
#   Add loess curve to plot, using fitted
#   values and sequence of X values
#

lines(yhats ~ grad.vals)

#####
#####
#
#   Trellis graphics provide an alternative
#   approach for graphical displays
#
#####
#####

trellis.par.set( col.whitebg() )

#
#   Basic trellis scatterplot
#

xyplot(turnout ~ hsgrad, data = Turnout,
   aspect = 1,
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

#
#   Use panel function to change plotting symbol color
#

xyplot(turnout ~ hsgrad, data = Turnout,
   aspect = 1,
   panel = function(x, y) {
   panel.xyplot(x, y, col = 1)},
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

#
#   Use panel function to fit a loess curve.
#   Note that the plotted curve is completely
#   separate from the loess object created earlier
#

xyplot(turnout ~ hsgrad, data = Turnout,
   aspect = 1,
   panel = function(x, y) {
   panel.xyplot(x, y, col = 1)
   panel.loess(x, y, span = .65, degree = 1,
      family = "symmetric")},
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

#
#   Create new set of loess fitted values
#   for the created sequence of X values. But
#   now, estimate standard errors for fitted values
#

yhats2 <- predict(smooth1, grad.vals, se = T)

summary(yhats2)

#
#   Create upper and lower boundaries of
#   an approximate 95% confidence envelope
#   for loess curve.
#
#   Note that the fitted values are part of 
#   a list, so separate elements of the list
#   must be specified.
#

lower <- yhats2$fit - (2 * yhats2$se.fit)
upper <- yhats2$fit + (2 * yhats2$se.fit)

#
#   Use panel functions to plot
#   loess curve from smooth1 object,
#   along with 95% confidence band
#

xyplot(turnout ~ hsgrad, data = Turnout,
   aspect = 1,
   panel = function(x, y) {
   panel.xyplot(x, y, col = 1)
   panel.lines(yhats2$fit ~ grad.vals, lty = 1)
   panel.lines(lower ~ grad.vals, lty = 2)
   panel.lines(upper ~ grad.vals, lty = 2)
   },
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

#
#   Of course, can accomplish the same
#   thing using traditional R graphics,
#   by creating plot, and adding lines
#

plot(turnout ~ hsgrad, data = Turnout,
   xlab = "High school graduation rate",
   ylab = "Voter turnout, 1992"
)

lines(yhats2$fit ~ grad.vals)

lines(lower ~ grad.vals, lty = 2)

lines(upper ~ grad.vals, lty = 2)

#
#   Use trellis graphics to plot
#   loess residuals against fitted
#   values, from object smooth1
#

xyplot(residuals(smooth1) ~ predict(smooth1),
   aspect = 1,
   panel = function(x, y) {
   panel.xyplot(x, y, col = 1)
   panel.abline(h = 0, lty = 2)},
   xlab = "Loess fitted values",
   ylab = "Loess residuals")

#
#   The identify function does not work
#   for the trellis graphics device.
#   So, recreate graph using traditional
#   R graphics in order to do so.
#

dev.off()

plot(residuals(smooth1) ~ predict(smooth1),
   xlab = "Loess fitted values",
   ylab = "Loess residuals")

abline(h = 0, lty = 2)

identify (predict(smooth1), residuals(smooth1),  row.names(Turnout))

#####
#####
#
#   Goodness of Fit
#
#   Start with Calculation of 
#   pseudo R-squared
#
#####
#####

denom.r2 <- sum((Turnout$turnout - mean(Turnout$turnout))^2) 

denom.r2

num.r2 <- sum(( predict(smooth1) - mean(predict(smooth1)))^2)

num.r2

pseudo.r2 <- num.r2 / denom.r2

pseudo.r2

#
#   Use Residual-Fit Spreadplot
#   for graphical fit measure
#

rfs(smooth1)



#####
#####
#
#   Obtain information to perform
#   approximate F test, comparing
#   loess smooth fit to linear fit
#
#####
#####


smooth2 <- loess(turnout ~ hsgrad, data=Turnout,
   span = .65, family = "gaussian",
   degree = 1)

summary(smooth2)

sum((residuals(smooth2) - mean(residuals(smooth2)))^2)

anova(lm(turnout ~ hsgrad, data=Turnout))

1 - pf(1.745, 3, 44)

###
###
#
#   Anova to compare models with different spans
#
###
###

lo1 <- loess(turnout ~ hsgrad, data = Turnout,
   span = .65, degree = 1, family = "symmetric")
   
lo2 <- loess(turnout ~ hsgrad, data = Turnout,
   span = .5, degree = 1, family = "symmetric")
   
anova(lo1, lo2)
###
###
#
#   Read Mondale vs Hart data, and use
#   Anova to compare models with different
#   polynomial degrees
#
###
###

Monhart <- read.table(file.choose(), header = T)

data(Monhart)

xyplot (monhart ~ day, data = Monhart,
   aspect = 1,
   panel = function (x, y) {
   panel.xyplot (x, y, col = 1)
   panel.loess (x, y, degree = 1,
     span = .5, family = "symmetric") },
   xlab = "Number of days into the 1984 primary campaign",
   ylab = "Percent for Mondale minus percent for Hart")

xyplot (monhart ~ day, data = Monhart,
   aspect = 1,
   panel = function (x, y) {
   panel.xyplot (x, y, col = 1)
   panel.loess (x, y, degree = 2,
     span = .5, family = "symmetric") },
   xlab = "Number of days into the 1984 primary campaign",
   ylab = "Percent for Mondale minus percent for Hart")

mh1 <- loess(monhart ~ day, data = Monhart,
   degree = 1, span = .5, family = "symmetric")
   
mh2 <- loess(monhart ~ day, data = Monhart,
   degree = 2, span = .5, family = "symmetric")
   
anova(mh1, mh2)
