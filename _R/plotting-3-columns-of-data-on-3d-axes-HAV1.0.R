# http://stackoverflow.com/questions/22853230/plotting-3-columns-of-data-on-3d-axes

# plotting 3 columns of data on 3d axes

# I have three columns of data and would like to plot them one as the x, one as the y and one as the z co-ordinates (latitude, longitude, and height from the first point) to make a 3d surface from them.

# Is there a simple way to do this?

# my code below somehow plots all three variables on the y and I'm not sure what it is doing on the x. thanks

setwd("~/")
#Sites <- read.csv("plotting3.csv", header = TRUE)
HA <- read.csv("field_82_3.csv", header = TRUE, as.is = TRUE)
#str(Sites)
str(HA)

library(lattice)

wireframe(as.matrix(Sites), scales = list(arrows = FALSE, 
                                          x = list(Sites$long),
                                          y = list(Sites$lat), 
                                          z = list(Sites$rel.height)), 
          xlab = "long", ylab = "lat", zlab = "height")

wireframe(as.matrix(cbind(HA$a, HA$lon, HA$lat)), 
          scales = list(arrows = FALSE, 
                        x = list(HA$lon),
                        y = list(HA$lat), 
                        z = list(HA$a)), 
          xlab = "Longitude", ylab = "Latitude", zlab = "Altitude")

# wireframe(...) requires a matrix where the row index will be used for x, the column index will be used for y, and the matrix cell values will be used for z, which is what you are seeing: the row index (1:20) is the x-axis, the column index ("rel.height", "lat", and "long") is the y-axis, and the values are the z-axis. Take a look at the volcano dataset to get a better idea of how this works. You have a set of points, not on a grid. Try cloud(rel.height~lat*long,Sites,pch=20,cex=3). -  jlhoward Apr 4 '14 at 5:01 

# thanks, but is there a way to join all the points to make a surface rather than a 3d scatterplot? -  user3122022 Apr 4 '14 at 23:58


# Based on the comments above it looks like you want an interpolated wireframe. This can be done using the interp(...) function in the akima package. (See this reference.)

library(akima)
library(lattice)

#reggrid <- interp(Sites$long, Sites$lat, Sites$rel.height, linear = TRUE, extrap = FALSE)
#reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "mean")
reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "user", 
                  dupfun = max)
HA2 <- subset(HA, !is.na(pro))
#reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = FALSE, duplicate = "mean")
reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = FALSE, duplicate = "user", 
                   dupfun = max)

class(reggrid) # list
names(reggrid) # "x" "y" "z"

x.ticks <- round(reggrid$x[seq(1,length(reggrid$x),length=5)],5)
y.ticks <- round(reggrid$y[seq(1,length(reggrid$y),length=5)],5)
wireframe(reggrid$z, xlab="Longitude",ylab="Latitude", zlab="Altitude",
          scales=list(x=list(labels=x.ticks),
                      y=list(labels=y.ticks),
                      arrows=FALSE),
          drape = TRUE , colorkey=TRUE)


# Personally, I find a contour plot much more useful.

#plot(Sites$long,Sites$lat,xlab="Longitude",ylab="Latitude")
#image  (reggrid,add=TRUE)
#contour(reggrid,add=TRUE)
#points (Sites$long,Sites$lat,pch = 16, col="blue")

plot(HA$lon, HA$lat, xlab = "Longitude", ylab = "Latitude")
image  (reggrid, add = TRUE)
contour(reggrid, add = TRUE)
points (HA$lon, HA$lat, pch = 16, col="blue", cex = 0.5)
# 1. how to make variable color code - mapping based on value?
# 2. how to use a different variable for color code? (see cross correlation Rmd - time color code)

# http://stackoverflow.com/questions/9946630/colour-points-in-a-plot-differently-depending-on-a-vector-of-values

#Create a function to generate a continuous color palette
#  rbPal <- colorRampPalette(c('red','blue'))
#This adds a column of color values based on the y values
# dat$Col <- rbPal(10)[as.numeric(cut(dat$y,breaks = 10))]
# plot(dat$x,dat$y,pch = 20,col = dat$Col)

plot(HA$lon, HA$lat, xlab = "Longitude", ylab = "Latitude")
image  (reggrid, add = TRUE)
contour(reggrid, add = TRUE)

#rbPal <- colorRampPalette(c('blue','red'))

# http://www.inside-r.org/r-doc/grDevices/colorRampPalette
# 'jet.colors' is "as in Matlab" (and hurting the eyes by over-saturation)
rbPal <- colorRampPalette(c("#00007F", "blue", "#007FFF", "cyan",
                            "#7FFF7F", "yellow", "#FF7F00", "red", "#7F0000"))

HA$Col <- rbPal(10)[as.numeric(cut(HA$pro, breaks = 10))]

points (HA$lon, HA$lat, pch = 16, col = HA$Col, cex = 1)

plot(HA$lon, HA$lat, xlab = "Longitude", ylab = "Latitude")
image  (reggrid, add = TRUE, col = gray((0:32)/32)) # col from help page
contour(reggrid, add = TRUE)
points (HA$lon, HA$lat, pch = 16, col = HA$Col, cex = 1)


# Finally, you might find it more useful to have a rotatable 3D surface, using the rgl package.

library(rgl)
zlim        <- range(reggrid$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
#persp3d(reggrid$x,reggrid$y,reggrid$z, col=colors, 
#        xlab="Longitude", ylab="Latitude",zlab="Rel.Height")
#aspect3d(1, 1, 0.25)
persp3d(reggrid$x,reggrid$y,reggrid$z, col = colors, 
        xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120))
# 1. how to use a different variable for color code?
# 2. change aspect ratio or increase z scale:  zlim = c(max, min)

zlim        <- range(reggrid2$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid2$z - zlim[1] + 1] # assign colors to heights for each point
open3d()
#aspect3d(1, 1, 0.5)
persp3d(reggrid$x, reggrid$y, reggrid$z, col = colors, 
        xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120))

class(reggrid)

# wireframe (static)
library(fields)
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = terrain.colors(128),
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)

# wireframe (static) with color based on another variable:  pro

drape.plot(reggrid$x, reggrid$y, reggrid$z, col = colors,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)


reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "user", 
                  dupfun = max)
reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = FALSE, duplicate = "user", 
                   dupfun = max)


# wireframe (static)
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = terrain.colors(128),
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)

# wireframe (static) with color based on another variable:  pro
zlim        <- range(reggrid2$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid2$z - zlim[1] + 1] # assign colors to heights for each point
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = colors,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)


reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = TRUE, duplicate = "user", 
                  dupfun = max)
reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = TRUE, extrap = TRUE, duplicate = "user", 
                   dupfun = max)


# wireframe (static)
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = terrain.colors(128),
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)

# wireframe (static) with color based on another variable:  pro
zlim        <- range(reggrid2$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid2$z - zlim[1] + 1] # assign colors to heights for each point
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = colors,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)

reggrid <- interp(HA$lon, HA$lat, HA$a, linear = FALSE, extrap = TRUE, duplicate = "user", 
                  dupfun = max)
reggrid2 <- interp(HA2$lon, HA2$lat, HA2$pro, linear = FALSE, extrap = TRUE, duplicate = "user", 
                   dupfun = max)


# wireframe (static)
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = terrain.colors(128),
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)

# wireframe (static) with color based on another variable:  pro
zlim        <- range(reggrid2$z, na.rm = TRUE)
zlen        <- zlim[2] - zlim[1] + 1
color.range <- rev(rainbow(zlen)) # height color lookup table
colors      <- color.range[reggrid2$z - zlim[1] + 1] # assign colors to heights for each point
drape.plot(reggrid$x, reggrid$y, reggrid$z, col = colors,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", zlim = c(90, 120),
           horizontal = FALSE)
