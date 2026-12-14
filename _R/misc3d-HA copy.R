## R code to reproduce plots in Dai Feng, Luke Tierney (2008):
## "Computing and Displaying Isosurfaces in R," Journal of Statistical
## Software 28(1), URL http://www.jstatsoft.org/v28/i01/.

# adapted to use with HA 2014 Stocks field "5A" data

library(misc3d)
library(rgl)
library(ggplot2)    # Called by ggmap
library(ggmap)      # Used for Google Earth style plots
library(colorRamps) # for matlab.like(...)


setwd("~/")
HA <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)

# 1st make a standard 2D map to see what it should look like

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

cbind(minX, maxX, minY, maxY, minZ, maxZ)

xlim <- c(minX, maxX)
xlim
ylim <- c(minY, maxY)
ylim
zlim <- c(minZ, maxZ)
zlim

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

summary(HA$lon)
summary(HA$lat)
summary(HA$a)

## Figure 1: Locations of earthquake epicenters rendered using rgl.
## Locations:
open3d()
#points3d(HA$lon/100, HA$lat/40, HA$a/1000, size = 2)
points3d(scale(HA$lon), scale(HA$lat), scale(HA$a), size = 2, zlim = c(38, 50))
box3d(col = "gray")
title3d(xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
## Add a density contour:
alt <- kde3d(HA$lon, HA$lat, HA$a, n = 40, lims = c(xlim, ylim, zlim))
class(alt) # list
names(alt) # "x" "y" "z" "d"
class(alt$d) # array
dim(alt$d) # 40 x 40 x 40
summary(alt$d)
contour3d(alt$d, level = exp(-12), x = scale(alt$x), y = scale(alt$y), z = scale(alt$z),
          color = "green", color2 = "gray", add = TRUE)


## Figure 2: Density contour surface for variables Sepal.Length,
## Sepal.Width, and Petal.Length from the iris data set, with false
## color showing the levels of the fourth variable, Petal.Width,
## predicted by aloess fit.
#de <- kde3d(iris[,1], iris[,2], iris[,3] ,n=40)
#fit <- loess(pro ~ lon + lat + a, data = HA, control = loess.control(surface = "direct"))
fit <- loess(pro ~ lon + lat, data = HA, control = loess.control(surface = "direct"))
class(fit) # loess
names(fit)
summary(fit$x, digits = 10)
summary(fit$y, digits = 10)
class(fit$fitted) # numeric
summary(fit$fitted, digits = 10) # negative values - use y = log(pro + 1) then exp(y)

#fitCols <- function(x, y, z) {
#    d <- data.frame(lon = x, lat = y, a = z)
#    p <- predict(fit, d)
#    k <- 32
#    terrain.colors(k)[cut(p, k, levels = FALSE)]
#}
fitCols <- function(x, y) {
  d <- data.frame(lon = x, lat = y)
  p <- predict(fit, d)
  k <- 32
  terrain.colors(k)[cut(p, k, levels = FALSE)]
}
contour3d(alt$d, 0.1, x = scale(alt$x), y = scale(alt$y), z = scale(alt$z), color = fitCols)
box3d(col = "gray")
title3d(xlab = "Latitude", ylab = "Longitude", zlab = "Altitude")











## Figure 12: Contour surface of kernel density estimate for the first
## three variables in the iris data set rendered using the four
## standard material settings.
alt <- kde3d(HA$lon, HA$lat, HA$a, n = 40, lims = c(xlim, ylim, zlim))
class(alt) # list
names(alt)
class(alt$d) # "array"
dim(alt$d) # 40 x 40 x 40
summary(alt$d)
#opar <- par(mar=c(1,1,4,1), mfrow=c(2,2))
for (m in c("default", "dull", "metal", "shiny")) {
    contour3d(alt$d, level = exp(-12), alt$x, alt$y, alt$z, color = "lightblue",
              engine = "standard", material = m)
    title(paste('material = "', m, '"', sep = ""))
}
#par(opar)





## Figure 13: Contour surface of kernel density estimate for the first
## three variables in the iris data set rendered using no additional
## shading and using two iterations of shading.
opar <- par(mar=c(1,1,4,1))
## no shading
contour3d(alt$d, 0.1, alt$x, alt$y, alt$z, color = "lightblue",
          engine = "standard", smooth = 0)
## shading with smooth=2
contour3d(alt$d, 0.1, alt$x, alt$y, alt$z, color = "lightblue",
          engine = "standard", smooth = 2)
par(opar)


## Figure 14: Surface plot of the Maunga Whau volcano with and without
## depth cuing and using smooth = 3 level shading.
z <- 2 * volcano
x <- 10 * (1:nrow(z))
y <- 10 * (1:ncol(z))
vtri <- surfaceTriangles(x, y, z, color =
                         function(x,y,z) {
                             cols <- terrain.colors(diff(range(z)))
                             cols[z - min(z) + 1]
                         })
opar <- par(mar = rep(0, 4))
## no depth cuing
drawScene(updateTriangles(vtri, material = "default", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE)
## with depth cuing
drawScene(updateTriangles(vtri, material = "default", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE,
          depth = 0.3)
par(opar)


class(volcano)
dim(volcano) # 87 x 61
class(alt) # list
class(alt$d) # "array"
dim(alt$d) # 40 x 40 x 40
class(alt$x) # "numeric"
length(alt$x) # 40
class(alt$y) # "numeric"
length(alt$y) # 40
class(alt$z) # "numeric"
length(alt$z) # 40

library(akima)
im1 <- with(HA, interp(lon, lat, a, duplicate = "user", dupfun = "max", nx = 25, ny = 25))
with(im1, image(x, y, z))

summary(im$x, digits = 10)
summary(HA$lon, digits = 10)
length(im$x) # 40 -> 25
length(HA$lon) # 44,746

summary(HA$lat, digits = 10)
summary(im$y, digits = 10)
length(im$y) # 40
length(HA$lat) # 44,746

im$x
im$y
im$z[1:10, 1:10]

X <- round(HA$lon, 4)
Y <- round(HA$lat, 5)
head(cbind(X, Y))

tabXY <- table(X, Y)
names(tabXY)

#for(i in seq_along(im$x)) {
#  for(j in seq_along(im$y)) {
#  }
#}

#im$z[im$z < minZ] <- NA
#with(im, image(x, y, z))

class(im1)
names(im1)
class(im1$x) # "numeric"
length(im1$x) # 40 -> 25
class(im1$y) # "numeric"
length(im1$y) # 40 -> 25
class(im1$z) # "matrix"
dim(im1$z) # 40 x 40 -> 25 x 25

z <- 2 * im1$z
x <- 10 * (1:nrow(im1$z))
y <- 10 * (1:ncol(im1$z))
vtri <- surfaceTriangles(x, y, z, color =
                           function(x,y,z) {
                             cols <- terrain.colors(diff(range(z)))
                             cols[z - min(z) + 1]
                           })
opar <- par(mar = rep(0, 4))
## no depth cuing
drawScene(updateTriangles(vtri, material = "default", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE)
par(opar)

fit <- kde2d(HA$lon, HA$lat, n = 25)
image(fit$z)

#eps <- 2500
#fit2$z <- fit$z
fit2$z <- fit$z/max(fit$z, na.rm = TRUE)
eps <- 0.01
fit2$z[fit2$z <= eps] <- NA
image(fit2$z)

im2 <- im1
im2$z[is.na(fit2$z)] <- NA
image(im1)
image(im2)

z <- 2 * im2$z
x <- 10 * (1:nrow(im2$z))
y <- 10 * (1:ncol(im2$z))
vtri <- surfaceTriangles(x, y, z, color =
                           function(x,y,z) {
                             cols <- terrain.colors(diff(range(z)))
                             cols[z - min(z) + 1]
                           })
opar <- par(mar = rep(0, 4))
## no depth cuing
drawScene(updateTriangles(vtri, material = "default", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE)

drawScene(updateTriangles(vtri, material = "default", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE)
drawScene(surfaceTriangles(x, y, z + 0.1, color = "black", smooth = 3),
          screen = list(x = 40, y = -40, z = -135), scale = FALSE, fill = FALSE, add = TRUE)
par(opar)


vtri <- local({
  z <- 2 * volcano
  x <- 10 * (1:nrow(z))
  y <- 10 * (1:ncol(z))
  surfaceTriangles(x, y, z, color="green3")
})
drawScene(vtri, scale = FALSE)
drawScene(vtri, screen=list(x=40, y=-40, z=-135), scale = FALSE)
drawScene(vtri, screen=list(x=40, y=-40, z=-135), scale = FALSE,
          perspective = TRUE)
drawScene(vtri, screen=list(x=40, y=-40, z=-135), scale = FALSE,
          perspective = TRUE, depth = 0.4)
