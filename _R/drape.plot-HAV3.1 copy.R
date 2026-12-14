# drape.plot-HAV3.0.R
# Robert A. Stevens
# 10/22/15
# Purpose:  Prototype 3D plots for Hadoop implementation
# Source:   http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields)     # for 'drape.plot' and 'tim.color'
library(akima)      # for 'interp'
library(Imap)       # for 'gdist'
library(tgp)        # for 'interp.loess'

# define constants
gridSize <- 15  # 10, 15, 20, 25, 30, e.g. 15 => 15m x 15m grid
                # increase if too many gaps or large gaps inside the interior of the field perimeter
useSpan  <- 0.5 # Span value used for interp.loess
zFactor  <- 2   # Z-axis (altitude) scale factor to intentionally exaggerate terrain
numColor <- 64  # Number of Colors for 'tim.color' (to look like a MATLAB plot)
isoTheta <- 30  # show isometric view with theta = 30
isoPhi   <- 30  # show isometric view with phi = 30

setwd("~/")
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE) # extracted from Hadoop
HA2 <- subset(HA, !is.na(pro)) # for smoothing pro - no missing values allowed

# scaling lon, lat to set number of columns/rows to get specified grid
# and z-axis (altitude, meters) to look proportional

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
im1 <- with(HA, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = useSpan))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))

# Make a table of occurences of lon/lat on a grid and identify cells with 0 values
# using 'cut' with x and y sequence with 'table'
xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))

# use cell counts = 0 as criterion to remove sections inside the convex hull with no data
# That is, make "im1" and "im2" NA after interpolation
im1$z[xyTable == 0] <- NA
im2$z[xyTable == 0] <- NA

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

# remove default wireframe box:  "box = FALSE"

#drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)


