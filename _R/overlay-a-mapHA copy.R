# http://stackoverflow.com/questions/6901238/overlay-a-map-on-top-of-a-3d-surface-map-in-r

library(rgl)

# Read the z (i.e. elevation) dimension from file
#z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
#create / open x y (i.e. easting and northing coordinates) dimensions 
#y=8*(1:ncol(z)) # Each point is 8 m^2
#x=8*(1:nrow(z))

setwd("~/")
#Sites <- read.csv("plotting3.csv", header = TRUE)
HA <- read.csv("field_82_3.csv", header = TRUE, as.is = TRUE)
HA2 <- subset(HA, !is.na(pro))

library(akima)

reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "user", 
                  dupfun = max)
reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = FALSE, duplicate = "user", 
                   dupfun = max)

names(reggrid)
summary(reggrid$z)
length(reggrid$x) # 40
length(reggrid$y) # 40
class(reggrid$z) # matrix
dim(reggrid$z) # 40 x 40

# See http://stackoverflow.com/questions/1896419/plotting-a-3d-surface-plot-with-contour-map-overlay-using-r for details of code below
zlim <- range(reggrid$z, na.rm = TRUE)
zlim
zlen <- zlim[2] - zlim[1] + 1
colorlut <- terrain.colors(zlen, alpha = 0) # height color lookup table
col <- colorlut[reggrid$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
rgl.surface(reggrid$x, reggrid$y, reggrid$z, col = col)


zlim        <- range(reggrid$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
persp3d(reggrid$x,reggrid$y,reggrid$z, col = colors, 
        xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120))
rgl.surface(reggrid$x, reggrid$y, reggrid$z, col = colors)

library(rgl)
z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
# Multiply z by 2 to accentuate the relief otherwise it looks a little bit flat.
z= z1*2

#create / open x y dimensions
y=8*(1:ncol(z))
x=8*(1:nrow(z))

trn = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
fv = trn*100
trnlim = range(fv)

fv.colors = colorRampPalette(c("white","tan4","darkseagreen1","chartreuse4")) ## define the color ramp
colorlut = fv.colors(100)c(1, 
                           seq(35,35,length.out=9),
                           seq(35,75,length.out=30),
                           seq(75,100,length.out=61))] 

# Assign colors to fv for each point
col = colorlut[fv-trnlim[1]+1 ] 
open3d()
rgl.surface(x,y,z,color=col) 


library(rgl)

# Read the z (i.e. elevation) dimension from file
z1 = matrix(scan("myfile.txt"),nrow=256, ncol=256, byrow=TRUE)
#create / open x y (i.e. easting and northing coordinates) dimensions 
y=8*(1:ncol(z)) # Each point is 8 m^2
x=8*(1:nrow(z))

# Read the terrain types from a file
trn = matrix(scan("terrain.txt"),nrow=256, ncol=256, byrow=TRUE)

# See http://stackoverflow.com/questions/1896419/plotting-a-3d-surface-plot-with-contour-map-overlay-using-r for details of code below
trnlim <- range(trn)
trnlen <- trnlim[2] - trnlim[1] + 1
colorlut <- terrain.colors(trnlen,alpha=0) # height color lookup table
col <- colorlut[ trn-trnlim[1]+1 ] # assign colors to heights for each point
open3d()
rgl.surface(x,y,z,color=col)

