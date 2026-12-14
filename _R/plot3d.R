# http://finzi.psych.upenn.edu/library/rasterVis/html/plot3d.html

#plot3D {rasterVis}  R Documentation
#Interactive 3D plot of a RasterLayer

#Description

#Make an interactive 3D plot (map) of a RasterLayer. This is a wrapper around surface3d in the rgl package. You can use decorate3d to add axes.

#Usage

## S4 method for signature 'RasterLayer'
#plot3D(x, maxpixels=1e5, 
#       zfac=1, drape=NULL, col=terrain.colors,
#       at=100, rev=FALSE,
#       useLegend=TRUE, adjust=TRUE, ...)
#Arguments

#x	
#a RasterLayer object

#maxpixels	
#Maximum number of pixels to use

#zfac	
#Numeric, to set the elevation scale relative to x and y

#drape	
#RasterLayer, to 'drape' colors representing the values of this layer on the 3D representation of layer x. In this casex typically has elevation data

#col	
#A color palette generating function such as rainbow, heat.colors, and topo.colors, or one or your own making

#at	
#A numeric variable of breakpoints defining intervals along the range of x or a number definining the number of intervals the range of x will be divided into.

#rev	
#Logical. If TRUE, the color palette values are reversed in order

#useLegend	
#Logical. If TRUE (default) the content of the slot x@legend@colortable is used instead of col and at.

#adjust	
#Logical. If TRUE, the x and y axes are scaled relative to the cell (z) values

#...	
#Any argument that can be passed to surface3d

#Author(s)

#Robert J. Hijmans and Oscar Perpiñán

#Examples

## Not run: 
## rgl is needed to use plot3D
library(rgl)
library(raster) # added
library(rasterVis) # added

data(volcano)
r <- raster(volcano)
extent(r) <- c(0, 610, 0, 870)

## level plot as reference
levelplot(r, col.regions=terrain.colors) # error without RasterViz loaded
levelplot(volcano, col.regions=terrain.colors) # regular version

plot3D(r)
## Use different colors with a predefined function
plot3D(r, col=rainbow)
## or with a custom function using colorRampPalette
myPal <- colorRampPalette(brewer.pal(11, 'PuOr'))
plot3D(r, col=myPal)

## With at you can define an homogeneus color table for different Rasters

r2 <- r + 100
r3 <- r + 200
s <- stack(r, r2, r3)

maxVal <- max(maxValue(s))
minVal <- min(minValue(s))
N <- 40
breaks <- seq(minVal, maxVal, length=N)

plot3D(r, at=breaks)
plot3D(r2, at=breaks)
plot3D(r3, at=breaks)

## Default: x-axis and y-axis are adjusted with z-values. Therefore,
## labels with decorate3d() are useless
plot3D(r, adjust=TRUE)
decorate3d()
## Compare the graphic limits
par3d('bbox')
## with the extent of the Raster
extent(r)

## Set adjust=FALSE to fix it
plot3D(r, adjust=FALSE)
decorate3d()
## Once again, compare the graphic limits
par3d('bbox')
## with the extent of the Raster
extent(r)

## zfac controls the z values so z-axis will be distorted
plot3D(r, adjust=FALSE, zfac=2)
decorate3d()
par3d('bbox')


## With drape you can disconnect the z-axis from the colors
drape <- cut(r^4, 4)
plot3D(r, drape=drape)
## Compare with:
plot3D(r, at=4)

## End(Not run)


# redo with HA data

setwd("~/")
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)
HA2 <- subset(HA, !is.na(pro))

library(akima)

reggrid1 <- with(HA , interp(lon, lat, a  , duplicate = "user", dupfun = "max", nx = 25, ny = 25))
reggrid2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = 25, ny = 25))

fit <- kde2d(HA$lon, HA$lat, n = 25)
image(fit$z)
fit2$z <- fit$z/max(fit$z, na.rm = TRUE) # scale density between 0 and 1
summary(as.vector(fit2$z))
library(ggplot2)
hist <- data.frame(z = as.vector(fit2$z))
str(hist)
qplot(z, data = hist, geom = "histogram", binwidth = 0.01)
eps <- 0.01
fit2$z[fit2$z <= eps] <- NA
image(fit2$z)

image(reggrid1)
im1$z <- reggrid1$z
im1$z[is.na(fit2$z)] <- NA
image(im1)

image(reggrid2)
im2$z <- reggrid2$z
im2$z[is.na(fit2$z)] <- NA
image(im2)



z <- im1$z # im1$z*2
levelplot(z, col.regions=terrain.colors) # regular version

r <- raster(z)
extent(r) <- c(0, 610, 0, 870) # skipped - needed?  how to determine?

## level plot as reference
levelplot(r, col.regions=terrain.colors) # error without RasterViz loaded


plot3D(r)
## Use different colors with a predefined function
plot3D(r, col=rainbow)
## or with a custom function using colorRampPalette
myPal <- colorRampPalette(brewer.pal(11, 'PuOr'))
plot3D(r, col=myPal)

## With at you can define an homogeneus color table for different Rasters

r2 <- r + 100
r3 <- r + 200
s <- stack(r, r2, r3)

maxVal <- max(maxValue(s))
minVal <- min(minValue(s))
N <- 40
breaks <- seq(minVal, maxVal, length=N)

plot3D(r, at=breaks)
plot3D(r2, at=breaks)
plot3D(r3, at=breaks)

## Default: x-axis and y-axis are adjusted with z-values. Therefore,
## labels with decorate3d() are useless
plot3D(r, adjust=TRUE)
decorate3d()
## Compare the graphic limits
par3d('bbox')
## with the extent of the Raster
extent(r)

## Set adjust=FALSE to fix it
plot3D(r, adjust=FALSE)
decorate3d()
## Once again, compare the graphic limits
par3d('bbox')
## with the extent of the Raster
extent(r)

## zfac controls the z values so z-axis will be distorted
plot3D(r, adjust=FALSE, zfac=2)
decorate3d()
par3d('bbox')


## With drape you can disconnect the z-axis from the colors
drape <- cut(r^4, 4)
class(drape)
drape
plot3D(r, drape=drape)
## Compare with:
plot3D(r, at=4)

# figure out how to change collors - drape another layer:  "plot3D(dem, drape = use)"

drape <- raster(im2$z)
class(drape)
drape
plot3D(r, drape=drape)

# then figure out how to add wireframe lines - WIP

class(im1$x) "numeric"
length(im1$x) # 25
dim(im1$z) # 25 x 25
summary(as.vector(im1$z))

library(rgl)
plot3d(im1$x, im1$y, im1$z) # rgl version
surface3d(x, y, z, color = col, back = "lines")




# http://stackoverflow.com/questions/24431883/add-flat-polygon-to-rastervis
plot3D(r, drape=drape)
library(rgl)
#polygon3d(im1$x, im1$y, im1$z, col = 'black') # error
polygon3d(im1$z, col = 'black')

polygon3d(im1$x, im1$y, z = rep(1000, length(im1$x)), col = 'red')
polygon3d(x, y, z=rep(120, 4), col = 'blue')
polygon3d(x, y, z=rep(140, 4), col = 'black')
decorate3d()
