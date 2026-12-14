# http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields)

# an obvious choice:
# Dr. R's favorite New  Zealand Volcano!


data(volcano)
class(volcano) # matrix
dim(volcano) # 87 x 61

M <- nrow(volcano)
N <- ncol(volcano)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

drape.plot(x, y, volcano, col = terrain.colors(128)) -> pm 

setwd("~/")
HA <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)

library(akima)
im1 <- with(HA, interp(lon, lat, a, duplicate = "user", dupfun = "max", nx = 25, ny = 25))
HA2 <- subset(HA, !is.na(pro))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = 25, ny = 25))

with(im1, image(x, y, z))
with(im2, image(x, y, z))

drape.plot(im1$x, im1$y, im1$z, col = terrain.colors(128))
drape.plot(im1$x, im1$y, im1$z, im2$z, col = terrain.colors(128))

fit <- kde2d(HA$lon, HA$lat, n = 25)
image(fit$z)
#eps <- 2500
#fit2$z <- fit$z
fit2$z <- fit$z/max(fit$z, na.rm = TRUE)
eps <- 0.01
fit2$z[fit2$z <= eps] <- NA
image(fit2$z)

class(im1) # list
names(im1)

im1a <- im1
im1a$z[is.na(fit2$z)] <- NA
image(im1)
image(im1a)

im2a <- im2
im2a$z[is.na(fit2$z)] <- NA
image(im2)
image(im2a)


drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 45, phi = 30)
drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = terrain.colors(128), theta = 45, phi = 30)

drape.plot(im1a$x, im1a$y, im1a$z, col = tim.colors(64), theta = 45, phi = 30)
drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 45, phi = 30)

minZ <- min(im1a$z, na.rm = TRUE)
maxZ <- max(im1a$z, na.rm = TRUE)

drape.plot(im1a$x, im1a$y, im1a$z, col = terrain.colors(128), theta = 45, phi = 30, 
           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
drape.plot(im1a$x, im1a$y, im1a$z, im2a$z, col = tim.colors(64), theta = 45, phi = 30, 
           zlim = c(minZ, maxZ + 20), horizontal = FALSE,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")
#decorate3d() # from RasterVis?  it works!  (discovered accidently)








# use different range for color scale and persp plot
# setting of border omits the mesh lines

#drape.plot(x, y, volcano, col = terrain.colors(128), zlim = c(0,300),
#            zlim2 = c(120, 165), border = NA)

# note tranparent color for facets outside the zlim2 range

#The projection has been saved in pm
# add a point marking the summit

#max(volcano)-> zsummit
#ix <- row(volcano)[volcano == zsummit]
#iy <- col(volcano)[volcano == zsummit]
#trans3d(x[ix], y[iy], zsummit, pm) -> uv
#points(uv, col = "magenta", pch = "+", cex = 2)

# overlay volcano wireframe with gradient in x direction. 

dz <- (volcano[1:(M - 1), 1:(N - 1)] - volcano[2:(M), 1:(N - 1)] +
       volcano[1:(M - 1), 2:(N)] - volcano[2:(M), 2:(N)])/2

# convert dz to a color scale:
zlim <- range(c(dz), na.rm = TRUE)
zcol <- drape.color(dz, zlim = zlim)$color.index

# wireframe with these colors 
persp(volcano, col = zcol, theta = 30, phi = 20)

# add legend using image.plot function 
#image.plot(zlim = zlim, legend.only = TRUE, horizontal = TRUE, col = zcol)

# overlay volcano wireframe with gradient in x direction. 

M <- nrow(im$z)
N <- ncol(im$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

#dz <- (im$z[1:(M - 1), 1:(N - 1)] - im$z[2:(M), 1:(N - 1)] +
#         im$z[1:(M - 1), 2:(N)] - im$z[2:(M), 2:(N)])/2
dz <- HA$pro

# convert dz to a color scale:
#zlim <- range(c(dz), na.rm = TRUE)
zlim <- range(dz, na.rm = TRUE)
zlim
zcol <- drape.color(dz, zlim = zlim)$color.index
length(zcol)

# wireframe with these colors 
persp(im$z, col = zcol, theta = 30, phi = 20)


