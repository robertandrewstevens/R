# http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields) # for 'drape.plot'
library(MASS)   # for 'kde2d'
library(akima)  # for 'interp'
library(Imap)   # for 'gdist'

setwd("~/")
HA <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)
HA2 <- subset(HA, !is.na(pro)) # for smoothing pro - no missing values allowed

#im1 <- with(HA, interp(lon, lat, a, duplicate = "user", dupfun = "max", nx = 25, ny = 25))
#im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = 25, ny = 25))

#with(im1, image(x, y, z))
#with(im2, image(x, y, z))

#drape.plot(im1$x, im1$y, im1$z, col = terrain.colors(128))
#drape.plot(im1$x, im1$y, im1$z, im2$z, col = terrain.colors(128))

# remove interpolated areas with no data inside the convex hull

#fit <- kde2d(HA$lon, HA$lat, n = 25)
#image(fit$z)
#fit2 <- fit
#fit2$z <- fit$z/max(fit$z, na.rm = TRUE)

#eps <- 0.1

#fit2$z[fit2$z <= eps] <- NA
#image(fit2$z)

#im1a <- im1
#im1a$z[is.na(fit2$z)] <- NA
#image(im1)
#image(im1a)

#im2a <- im2
#im2a$z[is.na(fit2$z)] <- NA
#image(im2)
#image(im2a)

#minZ <- min(im1a$z, na.rm = TRUE)
#maxZ <- max(im1a$z, na.rm = TRUE)

# assuming "isometric" view is theata = 30 and phi = 30 -- need to confirm

#drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
#drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
#           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

# figure out how to set number of columns/rows to get 10m x 10m grid
# figure out how to scale Altitude (z-axis - meters) to look "correct"



minX <- with(HA, min(lon, na.rm = TRUE))
maxX <- with(HA, max(lon, na.rm = TRUE))
minY <- with(HA, min(lat, na.rm = TRUE))
maxY <- with(HA, max(lat, na.rm = TRUE))
minZ <- with(HA, min(a, na.rm = TRUE))
maxZ <- with(HA, max(a, na.rm = TRUE))
cbind(minX, maxX, minY, maxY, minZ, maxZ)

xdist1 <- gdist(minX, minY, maxX, minY, units = "m") 
xdist2 <- gdist(minX, maxY, maxX, maxY, units = "m") 
xdist <- max(xdist1, xdist2)
xdist

ydist1 <- gdist(minX, minY, minX, maxY, units = "m") 
ydist2 <- gdist(maxX, minY, maxX, maxY, units = "m") 
ydist <- max(ydist1, ydist2)
ydist

zdist <- (maxZ - minZ)
zdist

cbind(zdist/xdist, zdist/ydist)

zScale <- max(zdist/xdist, zdist/ydist) # use min???
zScale

xinc <- round(xdist/10) # number of increments to give 10 m grid?
yinc <- round(ydist/10) # number of increments to give 10 m grid?
cbind(xinc, yinc)




im1 <- with(HA , interp(lon, lat, a  , duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))

class(im1$z)
dim(im1$z)

# try to make smoother

# http://www.inside-r.org/packages/cran/tgp/docs/interp.loess
library(tgp)
# random data
ed <- exp2d.rand()
# higher span = 0.5 required because the data is sparse
# and was generated randomly
ed.g <- interp.loess(ed$X[,1], ed$X[,2], ed$Z, span=0.5)
# perspective plot
persp(ed.g)
class(ed.g$z)
dim(ed.g$z)

im1 <- with(HA , interp.loess(lon, lat, a  , gridlen = c(xinc, yinc), span=0.5))
im2 <- with(HA2, interp.loess(lon, lat, pro, gridlen = c(xinc, yinc), span=0.5))

class(im1$z)
dim(im1$z)
class(im2$z)
dim(im2$z)

#summary(HA$lon)
#summary(HA$lat)

#fit <- with(HA, kde2d(lon, lat, n = c(xinc, yinc), h = c(width.SJ(lon), width.SJ(lat)))) # error
fit <- with(HA, kde2d(lon, lat, n = c(xinc, yinc)))
image(fit$z)
fit2 <- fit
fit2$z <- fit$z/max(fit$z, na.rm = TRUE)

eps <- 0.1

fit2$z[fit2$z <= eps] <- NA
image(fit2$z)

im1a <- im1
im1a$z[is.na(fit2$z)] <- NA
image(im1)
image(im1a$z)

im2a <- im2
im2a$z[is.na(fit2$z)] <- NA
image(im2)
image(im2a)

#minZ <- min(im1a$z, na.rm = TRUE)
#maxZ <- max(im1a$z, na.rm = TRUE)

#drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
#drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
#           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")


#drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
#drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
#           horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

#minX <- with(im1a, min(x, na.rm = TRUE))
#maxX <- with(im1a, max(x, na.rm = TRUE))
#minY <- with(im1a, min(y, na.rm = TRUE))
#maxY <- with(im1a, max(y, na.rm = TRUE))
#minZ <- with(im1a, min(z, na.rm = TRUE))
#maxZ <- with(im1a, max(z, na.rm = TRUE))

#cbind(minX, maxX, minY, maxY, minZ, maxZ) # same as before


#drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude",
#           xlim = c(minX, maxX), ylim = c(minY, maxY), zlim = c(minZ, maxZ))
#drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
#           horizontal = FALSE, scale = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

M <- nrow(im1a$z)
N <- ncol(im1a$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

#drape.plot(x, y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
#           horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
#drape.plot(x, y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
#           horizontal = FALSE,
#           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

drape.plot(x, y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
drape.plot(x, y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

# intentionally exaggerate Z-axis -- try 2X

drape.plot(x, y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
drape.plot(x, y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

# remove wireframe box

drape.plot(x, y, im1a$z, col = terrain.colors(128), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)
drape.plot(x, y, im1a$z, im2a$z, col = tim.colors(64), theta = 30, phi = 30, 
           horizontal = FALSE, scale = FALSE, expand = 2*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

