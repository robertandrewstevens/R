# drape.plot-HAV2.0.R
# Robert A. Stevens
# 10/20/15
# Purpose:  Prototype times series plots with loess for Tableau implementation, using Befort fleet
# Source:  http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields)     # for 'drape.plot' and 'tim.color'
library(MASS)       # for 'kde2d'
library(akima)      # for 'interp'
library(Imap)       # for 'gdist'
library(tgp)        # for 'interp.loess'
library(ggplot2)    # Called by ggmap
library(ggmap)      # Used for Google Earth style plots
library(colorRamps) # for matlab.like(...)
library(doBy)       # for 'summaryBy'

# define constants
gridSize <- 10  # for 10m x 10m grid

zFactor  <- 2   # Z-axis (altitude) scale factor to intentionally exaggerate terrain
numColor <- 64  # Number of Colors for 'tim.color' (to look like a MATLAB plot)
isoTheta <- 30  # show isometric view with theta = 30
isoPhi   <- 30  # show isometric view with phi = 30

setwd("~/")
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE) # extracted from Hadoop
HA2 <- subset(HA, !is.na(pro)) # for smoothing pro - no missing values allowed

# some additional EDA (not presented earlier) - combine ID

minX <- with(HA, min(lon, na.rm = TRUE))
minX <- round(minX, 4)

maxX <- with(HA, max(lon, na.rm = TRUE))
maxX <- round(maxX, 4)

minY <- with(HA, min(lat, na.rm = TRUE))
minY <- round(minY, 4)

maxY <- with(HA, max(lat, na.rm = TRUE))
maxY <- round(maxY, 4)

minZ <- with(HA, min(a, na.rm = TRUE))
minZ <- round(minZ, 4)

maxZ <- with(HA, max(a, na.rm = TRUE))
maxZ <- round(maxZ, 4)

#xlim <- c(minX, maxX)
#ylim <- c(minY, maxY)
#zlim <- c(minZ, maxZ)

mapLon <- with(HA, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
mapLat <- with(HA, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)
cbind(mapLon, mapLat)

cat("The location is:\n")
(revgeocode(c(mapLon, mapLat)))
# "Pebble Rd, Sharon Springs, KS 67758, USA"

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid')


plotTitle <- "Stocks Field 5A"
ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = a), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

HA$VIN <- as.factor(HA$serialnumber)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = VIN), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

table(HA$ycf) # all 650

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

cbind(xinc, yinc) # 160, 124

length(HA$lon) # 44746
length(unique(HA$lon)) # 1439
length(unique(HA$lon))/length(HA$lon) # 0.032 = 3.2%
length(unique(round(HA$lon, 0))) # 1
length(unique(round(HA$lon, 1))) # 2
length(unique(round(HA$lon, 2))) # 3
length(unique(round(HA$lon, 3))) # 20
length(unique(round(HA$lon, 4))) # 185 > 160

length(HA$lat) # 44746
length(unique(HA$lat)) # 437
length(unique(HA$lat))/length(HA$lat) # 0.0097 = 1.0%
length(unique(round(HA$lat, 0))) # 1
length(unique(round(HA$lat, 1))) # 1
length(unique(round(HA$lat, 2))) # 3
length(unique(round(HA$lat, 3))) # 12
length(unique(round(HA$lat, 4))) # 113 < 124, but "fairly" close
length(unique(round(HA$lat, 5))) # 437 - same as raw values

HA$lon2 <- round(HA$lon, 4)
HA$lat2 <- round(HA$lat, 4)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon2, y = lat2, color = a), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon2, y = lat2, color = pro), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))


alt <- summaryBy(a   ~ lon2 + lat2, data = HA, FUN = function(x) {mean(x, na.rm = TRUE)})
pro <- summaryBy(pro ~ lon2 + lat2, data = HA, FUN = function(x) {max (x, na.rm = TRUE)})

class(alt)
str(alt)
names(alt) <- c("lon", "lat", "a")
names(pro) <- c("lon", "lat", "pro")

str(alt)
str(pro)

# Dohn (10/19/15):
# "I like the altitude scaling.  However, I do not like the smoothing.  
# The smoothing removes the interesting transient insights from the results.  
# I would prefer much less or no smoothing."

# make altitude smoother (but not variable used for color - 'pro' in this case)
im1 <- with(alt, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
im2 <- with(pro, interp(lon, lat, pro, nx = xinc, ny = yinc))

# use 2D density to remove sections inside the convex hull with no data
fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
image(fit$z)
image(im1$z)
image(im2$z)
qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
fit$z[fit$z <= eps] <- NA
im1$z[is.na(fit$z)] <- NA
im2$z[is.na(fit$z)] <- NA
image(fit$z)
image(im1$z)
image(im2$z)

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

# remove default wireframe box

drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

# try making a table of occurences of lon/lat on a grid and identify cells with 0 values
# to make NA after interpolation
# try 'cut' with x and y sequence, make a 'table', convert to a matrix then use on "im1" and "im2"

length(im1$x) # 160
length(im1$y) # 124
summary(im1$x)
table(cut(HA$lon, breaks = im1$x))
table(cut(HA$lat, breaks = im1$y))
xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))
class(xyTable)
dim(xyTable) # 160 x 124
xyTable[1:10, 1:10]

xyMatrix <- as.matrix(xyTable, ncol = M, nrow = N)
class(xyMatrix)
xyMatrix[1:10, 1:10]

# make altitude smoother (but not variable used for color - 'pro' in this case)
im1 <- with(alt, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
im2 <- with(pro, interp(lon, lat, pro, nx = xinc, ny = yinc))

# use 2D density to remove sections inside the convex hull with no data
#fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
#fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
#image(fit$z)
image(im1$z)
image(im2$z)
#qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
#eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
#fit$z[fit$z <= eps] <- NA
im1$z[xyTable == 0] <- NA
im2$z[xyTable == 0] <- NA
image(fit$z)
image(im1$z)
image(im2$z)

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

# gaps in the interior of the convex hull

gridSize <- 15  # for 30m x 30m grid -> 15m x 15m
xinc   <- round(xdist/gridSize) # number of X-axis increments for grid
yinc   <- round(ydist/gridSize) # number of Y-axis increments for grid

cbind(xinc, yinc) # 53 x 41 -> 106 x 83

# make altitude smoother (but not variable used for color - 'pro' in this case)
im1 <- with(HA, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = 0.5))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))

xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))
dim(xyTable) # 53 x 41 -> 106 x 83


# use 2D density to remove sections inside the convex hull with no data
#fit <- with(alt, kde2d(lon, lat, n = c(xinc, yinc))) # change bandwith to remove edges?
#fit$z <- fit$z/max(fit$z, na.rm = TRUE) # scale between 0 and 1
#image(fit$z)
image(im1$z)
image(im2$z)
#qplot(x, data = data.frame(x = as.vector(fit$z)), geom = "histogram", binwidth = 0.01)
#eps      <- 0.6 # cutoff point for 2D density - might have to adjust to remove edges
#fit$z[fit$z <= eps] <- NA
im1$z[xyTable == 0] <- NA
im2$z[xyTable == 0] <- NA
#image(fit$z)
image(im1$z)
image(im2$z)

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

drape.plot(x, y, im1$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

# no gaps, but 30m x 30m grid size too big?  Check if any recommended size
# try 15m x 15m?
