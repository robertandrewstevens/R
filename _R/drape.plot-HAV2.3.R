# drape.plot-HAV2.3.R
# Robert A. Stevens
# 10/22/15
# Purpose:  Prototype times series plots with loess for Tableau implementation, using Befort fleet
# Source:  http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields)     # for 'drape.plot' and 'tim.color'
#library(MASS)       # for 'kde2d'
library(akima)      # for 'interp'
library(Imap)       # for 'gdist'
library(tgp)        # for 'interp.loess'
#library(ggplot2)    # Called by ggmap
#library(ggmap)      # Used for Google Earth style plots
#library(colorRamps) # for matlab.like(...)
#library(doBy)       # for 'summaryBy'

# define constants
gridSize <- 15  # 10, 15, 20, 25, 30, e.g. 15 => 15m x 15m grid
zFactor  <- 2   # Z-axis (altitude) scale factor to intentionally exaggerate terrain
numColor <- 64  # Number of Colors for 'tim.color' (to look like a MATLAB plot)
isoTheta <- 30  # show isometric view with theta = 30
isoPhi   <- 30  # show isometric view with phi = 30

setwd("~/")
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE) # extracted from Hadoop
HA2 <- subset(HA, !is.na(pro)) # for smoothing pro - no missing values allowed

# scaling lon, lat to set number of columns/rows to get specified grid
# and z-axis (altitude, meters) to look proportional

# redo with no rounding
minX <- with(HA, min(lon, na.rm = TRUE))
maxX <- with(HA, max(lon, na.rm = TRUE))
minY <- with(HA, min(lat, na.rm = TRUE))
maxY <- with(HA, max(lat, na.rm = TRUE))
minZ <- with(HA, min(a, na.rm = TRUE))
maxZ <- with(HA, max(a, na.rm = TRUE))

xdist1 <- gdist(minX, minY, maxX, minY, units = "m") 
xdist2 <- gdist(minX, maxY, maxX, maxY, units = "m") 
xdist  <- max(xdist1, xdist2)
xinc   <- round(xdist/gridSize) # number of X-axis increments for grid

ydist1 <- gdist(minX, minY, minX, maxY, units = "m") 
ydist2 <- gdist(maxX, minY, maxX, maxY, units = "m") 
ydist  <- max(ydist1, ydist2)
yinc   <- round(ydist/gridSize) # number of Y-axis increments for grid

zdist  <- (maxZ - minZ)
zScale <- max(zdist/xdist, zdist/ydist) # use min instead?

# Dohn (10/19/15):
# "I like the altitude scaling.  However, I do not like the smoothing.  
# The smoothing removes the interesting transient insights from the results.  
# I would prefer much less or no smoothing."

# make altitude smoother (but not variable used for color - 'pro' in this case)
#im1 <- with(alt, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
#im2 <- with(pro, interp(lon, lat, pro, nx = xinc, ny = yinc))

# use 2D density to remove sections inside the convex hull with no data
#fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
#fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
#image(fit$z)
#image(im1$z)
#image(im2$z)
#qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
#eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
#fit$z[fit$z <= eps] <- NA
#im1$z[is.na(fit$z)] <- NA
#im2$z[is.na(fit$z)] <- NA
#image(fit$z)
#image(im1$z)
#image(im2$z)

#M <- nrow(im1$z)
#N <- ncol(im1$z)
#x <- seq(0, 1, , M)
#y <- seq(0, 1, , N)

# remove default wireframe box

#drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

#drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
#           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

# try making a table of occurences of lon/lat on a grid and identify cells with 0 values
# to make NA after interpolation
# try 'cut' with x and y sequence, make a 'table', convert to a matrix then use on "im1" and "im2"

#xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))

# make altitude smoother (but not variable used for color - 'pro' in this case)
#im1 <- with(alt, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
#im2 <- with(pro, interp(lon, lat, pro, nx = xinc, ny = yinc))

# use 2D density to remove sections inside the convex hull with no data
#fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
#fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
#image(fit$z)
#image(im1$z)
#image(im2$z)
#qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
#eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
#fit$z[fit$z <= eps] <- NA
#im1$z[xyTable == 0] <- NA
#im2$z[xyTable == 0] <- NA
#image(fit$z)
#image(im1$z)
#image(im2$z)

#M <- nrow(im1$z)
#N <- ncol(im1$z)
#x <- seq(0, 1, , M)
#y <- seq(0, 1, , N)

#drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

#drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
#           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

# gaps in the interior of the convex hull


#xinc   <- round(xdist/gridSize) # number of X-axis increments for grid
#yinc   <- round(ydist/gridSize) # number of Y-axis increments for grid

#cbind(xinc, yinc) # 53 x 41 -> 106 x 83

# make altitude smoother (but not variable used for color - 'pro' in this case)
im1 <- with(HA, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))

xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))
#dim(xyTable) # 53 x 41 -> 106 x 83


# use 2D density to remove sections inside the convex hull with no data
#fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
#fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
#image(fit$z)
#image(im1$z)
#image(im2$z)
#qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
#eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
#fit$z[fit$z <= eps] <- NA
im1$z[xyTable == 0] <- NA
im2$z[xyTable == 0] <- NA
#image(fit$z)
#image(im1$z)
#image(im2$z)

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

#drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)
