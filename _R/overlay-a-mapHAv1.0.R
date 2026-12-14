# http://stackoverflow.com/questions/6901238/overlay-a-map-on-top-of-a-3d-surface-map-in-r

library(rgl)

# Read the z (i.e. elevation) dimension from file
#z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
#create / open x y (i.e. easting and northing coordinates) dimensions 
#y=8*(1:ncol(z)) # Each point is 8 m^2
#x=8*(1:nrow(z))

setwd("~/")
#Sites <- read.csv("plotting3.csv", header = TRUE)
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)
HA2 <- subset(HA, !is.na(pro))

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

library(akima)

#reggrid1 <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "user", 
#                  dupfun = max)
#reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = FALSE, duplicate = "user", 
#                   dupfun = max)

reggrid1 <- with(HA , interp(lon, lat, a  , duplicate = "user", dupfun = "max", nx = 25, ny = 25))
reggrid2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = 25, ny = 25))

names(reggrid1)
#summary(reggrid1$z)
length(reggrid1$x) # 40 -> 25
length(reggrid1$y) # 40 -> 25
class(reggrid1$z) # matrix
dim(reggrid1$z) # 40 x 40 -> 25 x 25

# See http://stackoverflow.com/questions/1896419/plotting-a-3d-surface-plot-with-contour-map-overlay-using-r for details of code below
zlim <- range(reggrid1$z, na.rm = TRUE)
zlim
zlen <- zlim[2] - zlim[1] + 1
colorlut <- terrain.colors(zlen, alpha = 0) # height color lookup table
col <- colorlut[reggrid$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
#rgl.surface(reggrid1$x, reggrid1$y, reggrid1$z, col = col)
#rgl.surface(scale(reggrid1$x), scale(reggrid1$y), scale(reggrid1$z), col = col)
rgl.surface(reggrid1$x/1, reggrid1$y/1, reggrid1$z/1000, col = col)

zlim        <- range(reggrid1$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid1$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
persp3d(reggrid1$x,reggrid1$y,reggrid1$z, col = colors, 
        xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(minZ, maxZ + 20))
rgl.surface(reggrid1$x, reggrid1$y, reggrid1$z/1000, col = colors)

library(rgl)
#z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
# Multiply z by 2 to accentuate the relief otherwise it looks a little bit flat.
z = reggrid1$z*2

#create / open x y dimensions
y=8*(1:ncol(z))
x=8*(1:nrow(z))

#trn = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
fv = reggrid2$z*100
trnlim = range(fv)

fv.colors = colorRampPalette(c("white", "tan4", "darkseagreen1", "chartreuse4")) ## define the color ramp
colorlut = fv.colors(100)c(1, seq(35,35,length.out=9), seq(35,75,length.out=30), seq(75,100,length.out=61))] 

# Assign colors to fv for each point
col = colorlut[fv-trnlim[1]+1 ] 
open3d()
rgl.surface(x,y,z,color=col) 


library(rgl)

# Read the z (i.e. elevation) dimension from file
#z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
#create / open x y (i.e. easting and northing coordinates) dimensions 
#y=8*(1:ncol(z)) # Each point is 8 m^2
#x=8*(1:nrow(z))

# Read the terrain types from a file
#trn = matrix(scan("terrain.txt"),nrow=256, ncol=256, byrow=TRUE)
trn = reggrid2$z

# See http://stackoverflow.com/questions/1896419/plotting-a-3d-surface-plot-with-contour-map-overlay-using-r for details of code below
trnlim <- range(trn, na.rm = TRUE)
trnlim
trnlen <- trnlim[2] - trnlim[1] + 1
trnlen
colorlut <- terrain.colors(trnlen,alpha=0) # height color lookup table
col <- colorlut[ trn-trnlim[1]+1 ] # assign colors to heights for each point
open3d()
rgl.surface(x,y,z,color=col)


fit <- kde2d(HA$lon, HA$lat, n = 25)
image(fit$z)
#eps <- 2500
#fit2$z <- fit$z
fit2$z <- fit$z/max(fit$z, na.rm = TRUE)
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

#create / open x y dimensions
y <- 10*(1:ncol(z)) # 8*(1:ncol(z))
x <- 10*(1:nrow(z)) # 8*(1:nrow(z))

zlim <- range(im1$z, na.rm = TRUE)
zlim
zlen <- zlim[2] - zlim[1] + 1
colorlut <- terrain.colors(zlen, alpha = 0) # height color lookup table
col <- colorlut[im1$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
rgl.surface(im1$x/1, im1$y/1, im1$z/1000, col = col, smooth = TRUE)

# https://www.stat.auckland.ac.nz/~ihaka/120/Tutorials/lab09.html
#rgl.surface(reggrid$y, reggrid$x, reggrid$z + 0.01, color="black", smooth=TRUE,
#            specular = "#000000",
#            ambient="#555555",
#            front = "line")
rgl.surface(im1$x, im1$y, (im1$z - 0.1)/1000, color = "black", smooth = TRUE,
            specular = "#000000",
            ambient="#555555",
            back = "line")

trn = im2$z
trnlim <- range(trn, na.rm = TRUE)
trnlim
trnlen <- trnlim[2] - trnlim[1] + 1
trnlen
colorlut <- terrain.colors(trnlen,alpha=0) # height color lookup table
col <- colorlut[ trn-trnlim[1]+1 ] # assign colors to heights for each point
open3d()
rgl.surface(im1$x, im1$y, im1$z/1000, color = col)
rgl.surface(im1$x, im1$y, (im1$z - 0.1)/1000, color = "black", smooth = TRUE,
            specular = "#000000",
            ambient="#555555",
            back = "line")

rgl.surface(im1$x, im1$y, im1$z/1000, color = col)
rgl.surface(im1$x, im1$y, (im1$z - 0.1)/1000, color = "black", smooth = TRUE,
            back = "line")
