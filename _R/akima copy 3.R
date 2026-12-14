# http://cran.r-project.org/web/packages/akima/akima.pdf


# akima:  Waveform Distortion Data for Bivariate Interpolation

library(rgl)
data(akima)

# data
rgl.spheres(akima$x, akima$z, akima$y, 0.5, color="red")
rgl.bbox()

# bivariate linear interpolation
# interp:
akima.li <- interp(akima$x, akima$y, akima$z,
                   xo=seq(min(akima$x), max(akima$x), length = 100),
                   yo=seq(min(akima$y), max(akima$y), length = 100))
# interp surface:
rgl.surface(akima.li$x,akima.li$y,akima.li$z,color="green",alpha=c(0.5))
# interpp:
akima.p <- interpp(akima$x, akima$y, akima$z,
                   runif(200,min(akima$x),max(akima$x)),
                   runif(200,min(akima$y),max(akima$y)))
# interpp points:
rgl.points(akima.p$x,akima.p$z , akima.p$y,size=4,color="yellow")
# bivariate spline interpolation
# data
rgl.spheres(akima$x,akima$z , akima$y,0.5,color="red")
rgl.bbox()
# bivariate cubic spline interpolation
# interp:
akima.si <- interp(akima$x, akima$y, akima$z,
                   xo=seq(min(akima$x), max(akima$x), length = 100),
                   yo=seq(min(akima$y), max(akima$y), length = 100),
                   linear = FALSE, extrap = TRUE)
# interp surface:
rgl.surface(akima.si$x,akima.si$y,akima.si$z,color="green",alpha=c(0.5))
# interpp:
akima.sp <- interpp(akima$x, akima$y, akima$z,
                    runif(200,min(akima$x),max(akima$x)),
                    runif(200,min(akima$y),max(akima$y)),
                    linear = FALSE, extrap = TRUE)
# interpp points:
rgl.points(akima.sp$x,akima.sp$z , akima.sp$y,size=4,color="yellow")
## End

#aspline: Univariate Akima interpolation

# regular spaced data
x <- 1:10
y <- c(rnorm(5), c(1,1,1,1,3))
xnew <- seq(-1, 11, 0.1)
plot(x, y, ylim=c(-3, 3), xlim=range(xnew))
lines(spline(x, y, xmin=min(xnew), xmax=max(xnew), n=200), col="blue")
lines(aspline(x, y, xnew), col="red")
lines(aspline(x, y, xnew, method="improved"), col="black", lty="dotted")
lines(aspline(x, y, xnew, method="improved", degree=10), col="green", lty="dashed")

## irregular spaced data
x <- sort(runif(10, max=10))
y <- c(rnorm(5), c(1,1,1,1,3))
xnew <- seq(-1, 11, 0.1)
plot(x, y, ylim=c(-3, 3), xlim=range(xnew))
lines(spline(x, y, xmin=min(xnew), xmax=max(xnew), n=200), col="blue")
lines(aspline(x, y, xnew), col="red")
lines(aspline(x, y, xnew, method="improved"), col="black", lty="dotted")
lines(aspline(x, y, xnew, method="improved", degree=10), col="green", lty="dashed")

## an example of Akima, 1991
x <- c(-3, -2, -1, 0, 1, 2, 2.5, 3)
y <- c( 0, 0, 0, 0, -1, -1, 0, 2)
plot(x, y, ylim=c(-3, 3))
lines(spline(x, y, n=200), col="blue")
lines(aspline(x, y, n=200), col="red")
lines(aspline(x, y, n=200, method="improved"), col="black", lty="dotted")
lines(aspline(x, y, n=200, method="improved", degree=10), col="green", lty="dashed")

# interp: Gridded Bivariate Interpolation for Irregular Data

data(akima)
plot(y ~ x, data = akima, main = "akima example data")
with(akima, text(x, y, formatC(z,dig=2), adj = -0.1))
## linear interpolation
akima.li <- interp(akima$x, akima$y, akima$z)
image (akima.li, add=TRUE)
contour(akima.li, add=TRUE)
points (akima, pch = 3)
## increase smoothness (using finer grid):
akima.smooth <- with(akima, interp(x, y, z, xo=seq(0,25, length=100),
                     yo=seq(0,20, length=100)))
image (akima.smooth, main = "interp(<akima data>, *) on finer grid")
contour(akima.smooth, add = TRUE, col = "thistle")
points(akima, pch = 3, cex = 2, col = "blue")

# use triangulation package to show underlying triangulation:
if(library(tripack, logical.return=TRUE))
  plot(tri.mesh(akima), add=TRUE, lty="dashed")

# use only 15 points (interpolation only within convex hull!)
akima.part <- with(akima, interp(x[1:15], y[1:15], z[1:15]))
image(akima.part)
title("interp() on subset of only 15 points")
contour(akima.part, add=TRUE)
points(akima$x[1:15],akima$y[1:15], col = "blue")

## spline interpolation, two variants (AMS 526 "Old", AMS 761 "New")
## -----------------------------------------------------------------
## "Old": use 5 points to calculate derivatives -> many NAs
akima.sO <- interp.old(akima$x, akima$y, akima$z,
                       xo=seq(0,25, length=100), yo=seq(0,20, length=100), ncp=5)
table(is.na(akima.sO$z)) ## 3990 NA’s; = 40 %
akima.sO <- with(akima,
                 interp.old(x,y,z, xo=seq(0,25, length
                 image (akima.sO, main = "interp.old(*, ncp = 4) [almost useless]")
                contour(akima.sO, add = TRUE)
                
## "New:"
akima.spl <- with(akima, interp.new(x,y,z, xo=seq(0,25, length=100),
                                                                              yo=seq(0,20, length=100)))
                                          ## equivalent call via setting linear=FALSE in interp():
                                          akima.spl <- with(akima, interp(x,y,z, xo=seq(0,25, length=100),
                                                                          yo=seq(0,20, length=100),
                                                                          linear=FALSE))
                                          contour(akima.spl, main = "smooth interp(*, linear = FALSE)")
                                          points(akima)
                                          full.pal <- function(n) hcl(h = seq(340, 20, length = n))
                                          cool.pal <- function(n) hcl(h = seq(120, 0, length = n) + 150)
                                          warm.pal <- function(n) hcl(h = seq(120, 0, length = n) - 30)
                                          filled.contour(akima.spl, color.palette = full.pal,
                                                         plot.axes = { axis(1); axis(2);
                                                                       title("smooth interp(*, linear = FALSE)");
                                                                       points(akima, pch = 3, col= hcl(c=100, l = 20))})
                                          # no extrapolation!
                                          ## example with duplicate points :
                                          data(airquality)
                                          air <- subset(airquality,
                                                        !is.na(Temp) & !is.na(Ozone) & !is.na(Solar.R))
                                          # gives an error {duplicate ..}:
                                          try( air.ip <- interp(air$Temp,air$Solar.R,air$Ozone, linear=FALSE) )
                                          # use mean of duplicate points:
                                          air.ip <- with(air, interp(Temp, Solar.R, log(Ozone), duplicate = "mean",
                                                                     linear = FALSE))
                                          image(air.ip, main = "Airquality: Ozone vs. Temp and Solar.R")
                                          with(air, points(Temp, Solar.R))

