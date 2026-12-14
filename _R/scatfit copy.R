library(latticeExtra)
library(datasets)

# Create a residual dependence plot
resdep <- function(res, x, ...) {
    rplt <- xyplot(res ~ x, ylab="Residuals", ...)
    rplt <- rplt + layer(panel.loess(x, y, degree=2, span=2/3))
    rplt <- rplt + layer(panel.abline(h=0, col="grey"))
    return(rplt)
}

# Find xlim or ylim from data
getlim <- function(x) {
    r <- range(x)
    d <- diff(r)/20
    return( c( r[1]-d, r[2]+d ))
}

# Banking

# This code is from R Graphics, by Paul Murrell (1st edn), p 142.
# Didn't look quite right until I added aspect arg to plot2.
spots <- by(sunspots, gl(235, 12, lab=1749:1983), mean)
plot1 <- xyplot(spots ~ 1749:1983, xlab="", type="l",
                main=list("Average Yearly Sunspots", cex=2),
                scales=list(x=list(alternating=2)))
plot2 <- xyplot(spots ~ 1749:1983, xlab="Year", type="l", aspect="xy",
                sub=list("Assembled w/ plot command", cex=1.5))
print(plot1, position=c(0, 0.2, 1, 1), more=T)
print(plot2, position=c(0, 0, 1, 0.33))

# LOESS PARAMETERS

# Generate data that Cleveland uses in his fig 3.6.

# First step: make up the data.
x <- seq(5, 10, length=150)
z <- seq(0, 1, length=50)

# f1 increases with z at an increasing rate
f1 <- -(1-z)^0.5

# f2 wiggles
f2 <- sin(z*2*pi)

#f3 increases with z at a decreasing rate
f3 <- 0.5*z^2

# glue the 3 fs together
y <- 5 + c(f1, f2, f3)

# Currently, y has kinks--it isn't very smooth.  Cleveland wanted a smooth
# curve, so he used loess to make one.  Here's his code.
# The evaluation arg ensures that we get 150 x values.
fit <- loess.smooth(x, y, degree = 2, family = "g", span = .5,
                    evaluation=150)

# To this smooth curve, Cleveland adds normally distributed noise.
set.seed(20)   # ensure that each run produces same random numbers
y <- fit$y + rnorm(150, 0, .2)
x <- fit$x

# Now we have the data set that Cleveland used.  First plot the data:
plt <- xyplot(y ~ x)

# Add loess w/ degree 2 (local regressions are quadratic) as blue line
plt <- plt + layer(panel.loess(x, y, degree = 2, family = "gaussian",
                               span = .3))
# Add loess w/ degree 1 (local regressions are linear) as red line
plt <- plt + layer(panel.loess(x, y, degree = 1, family = "gaussian",
                               span = .3, col="red"))

plt

# The 2nd-degree gives better fit.  We can also see this in resdep plots

# Degree 1
model <- loess(y ~ x, degree=1, span=0.3)
res1 <- residuals(model)
reslim <- getlim(res1) # ylim for residual plots
resdep(res1, x, main="Loess Degree 1 Residuals", ylim=reslim)

# Degree 2
model <- loess(y ~ x, degree=2, span=0.3)
res2 <- residuals(model)
resdep(res2, x, main="Loess Degree 2 Residuals", ylim=reslim)

# The other crucial loess parameter is span, which regulates the
# degree of smoothing.

# The data
plt <- xyplot(y ~ x)

# Several spans
plt <- plt + layer(panel.loess(x, y, degree=2, span = 0.3, col="violet"))
plt <- plt + layer(panel.loess(x, y, degree=2, span=0.75, col="blue"))
plt <- plt + layer(panel.loess(x, y, degree=2, span = 1, col="green"))
plt <- plt + layer(panel.loess(x, y, degree=2, span = 2, col="red"))

plt

# The various methods for plotting loess have inconsistent defaults:
model <- loess(y ~ x)
plt <- xyplot(y ~ x)
plt <- plt + layer(panel.loess(x, y, col="green"))
plt <- plt + layer(panel.xyplot(x, fitted(model), col="red"))
plt <- plt + layer(panel.smoother(y~x, col="blue"))
plt

##########################################################################

# Cleveland's ganglion data set
ganglion <- read.table("ganglion.txt", header=T)

# Straight line fit
model <- lm(cp.ratio ~ area, data=ganglion)
res <- residuals(model)
reslim <- getlim(res) # ylim for residual plots

plt <- xyplot(cp.ratio ~ area, data = ganglion)
plt <- plt + layer(panel.abline(reg=model))
plt
resdep(res, ganglion$area, ylim=reslim)

# Quadratic fit
model <- lm(cp.ratio ~ area + I(area^2), data=ganglion)
b <- coef(model)
res <- residuals(model)
plt <- xyplot(cp.ratio ~ area, data = ganglion)
#plt <- plt + layer(panel.curve(b[1] + b[2]*x + b[3]*x^2))
plt <- plt + layer(panel.smoother(y ~ x + I(x^2), method="lm"))
plt
resdep(res, ganglion$area, ylim=reslim)

# Loess fit
model <- loess(cp.ratio ~ area, data=ganglion, degree=2, span=0.75)
res <- residuals(model)
plt <- xyplot(cp.ratio ~ area, data = ganglion)
plt <- plt + layer(panel.loess(ganglion$area, fitted(model), degree=2))
plt
resdep(res, ganglion$area, ylim=reslim)

# Better but not great.  We ought to check for nonuniform spread.
# Here's a spread-location (sl) plot:
slplt <- xyplot(sqrt(abs(residuals(model))) ~ fitted(model))
slplt <- slplt + layer(panel.smoother(x,y, degree=1, span=2))
slplt <- update(slplt, aspect=1,
              main="Spread-Location (SL) Plot",
              xlab = "Fitted Values",
              ylab = "Square Root Absolute Residual")
slplt

# We clearly have a problem with monotone spread.  Since spread
# increases with fitted value, we might hope to correct things by
# logging the dependent variable.

# Straight line semilog fit
model <- lm(log10(cp.ratio) ~ area, data=ganglion)
res <- residuals(model)
reslim <- getlim(res) # ylim for residual plots

plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.abline(reg=model))
plt
resdep(res, ganglion$area, ylim=reslim)

# Quadratic fit
model <- lm(log10(cp.ratio) ~ area + I(area^2), data=ganglion)
res <- residuals(model)
plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.smoother(fitted(model)~x))
plt
resdep(res, ganglion$area, ylim=reslim)

# Loess fit w/ span=0.75
myspan <- 0.75
model <- loess(log10(cp.ratio) ~ area, data=ganglion, degree=1, span=myspan)
res <- residuals(model)
plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.loess(x,y,degree=1,span=myspan))
plt
resdep(res, ganglion$area, ylim=reslim)

# Less smoothing
myspan <- 0.4
model <- loess(log10(cp.ratio) ~ area, data=ganglion, degree=1,span=myspan)
res <- residuals(model)
plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.loess(x,y,degree=1,span=myspan))
plt
rplt <- resdep(res, ganglion$area, ylim=reslim)
rplt

# Too little
myspan <- 0.3
model <- loess(log10(cp.ratio) ~ area, data=ganglion, degree=1,span=myspan)
res <- residuals(model)
plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.loess(x,y,degree=1,span=myspan))
plt
rplt <- resdep(res, ganglion$area, ylim=reslim)
rplt

# Back to span=0.4
myspan <- 0.4
model <- loess(log10(cp.ratio) ~ area, data=ganglion, degree=1,span=myspan)
res <- residuals(model)
plt <- xyplot(log10(cp.ratio) ~ area, data = ganglion)
plt <- plt + layer(panel.loess(x,y,degree=1,span=myspan))
plt
rplt <- resdep(res, ganglion$area, ylim=reslim)
rplt

# Check for nonuniform spread.
slplt <- xyplot(sqrt(abs(residuals(model))) ~ fitted(model))
slplt <- slplt + layer(panel.smoother(x,y, degree=2,span=2/3))
slplt <- update(slplt, aspect=1,
              main="Spread-Location (SL) Plot",
              xlab = "Fitted Values",
              ylab = "Square Root Absolute Residual")
slplt

# Now the sl plot is almost flat.  It decreases a little with fitted
# value, so the log transform might have been a little too strong.
# Perhaps we ought to try a sqrt transform instead.  But I call this
# good enough.  Let's add labels.

plt <- update(plt, xlab = "Area (square mm)", ylab="CP Ratio")
plt
rplt <- update(rplt, xlab = "Area (square mm)", ylab="Residuals")
rplt

# Final step: an r-f spread plot.
rfs(model)

# Conclusion: log CP ratio increases roughly linearly with area.

