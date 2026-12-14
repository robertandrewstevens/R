# https://www.stat.auckland.ac.nz/~ihaka/120/Tutorials/lab09.html

# Three-D Visualisation and Animation


# The OpenGL Library

# In this lab we'll look at some fancier visualisation techniques. In particular we'll take a peek at the use of the Silicon Graphics OpenGL graphics library. OpenGL is standard set of graphics utilities which is used in all kinds of applications, from scientific visualisation to gaming.

# In R, the interface to this is through the rgl library. You can gain access to rgl with the command

library(rgl)

# You only need to do this once.

# There is a slight bug in the version of rgl installed in the lab and you should "patch" it by pasting the following lines into R.

rgl.quads = function (x, y, z, ...) {
  rgl.primitive("quadrangles", x, y, z, ...)
}

# Once you've done this you are ready to go.

# A First Example

# As first example. let's construct a simple 3-d plot. We'll do this with the cherry tree data, which gives the volume of timber milled from a tree as a function of its height and girth (thickness).

# The first thing we need to do is to load up the data. It is built in to R and we can load it with the command

data(trees)
class(trees) # matrix
dim(trees) # 31 x 3

setwd("~/")
HA <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)

summary(HA$a) # min = 90.87, max = 96.12

elevation <- cbind(HA$lon, HA$lat, HA$a)
class(elevation) # matrix
dim(elevation) # 4841 x 3

# To get a quick 2-d look at data, produce a scatterplot matrix.

pairs(trees)
pairs(elevation)

# Now let's produce the 3-d plot. The first step is to scale the data so that the units on the x, y, and z axes are comparable. You can do this with the command

trees = scale(trees)
elevation2 <- scale(elevation)

# Now we set up some basic lighting to help us see whats going on. We'll place the light 45 degrees to our right (theta) and at an elevation of 45 degrees (phi). We'll also hold the light fixed as the points are moved.

rgl.clear()
rgl.clear("lights")
rgl.light(theta = 45, phi = 45, viewpoint.rel=TRUE)

# These commands should open a small (emplty) graphics window. You should be able to resize the window by dragging its lower right corner.

# Now we'll draw small yellow spheres (radius .1) at the locations of the data points. The specular and ambient parameters describe how the spheres reflect light.

rgl.spheres(trees[ , 1], trees[ , 3], trees[ , 2], r = 0.1,
            specular = "#FFFFFF",
            ambient = "#222222",
            color = "yellow")

rgl.clear()
rgl.clear("lights")
rgl.light(theta = 45, phi = 45, viewpoint.rel=TRUE)

rgl.spheres(elevation2[ , 1], elevation2[ , 3], elevation2[ , 2], r = 0.1,
            specular = "#FFFFFF",
            ambient = "#222222",
            color = "yellow")

# You should now see a set of yellow spheres in the graphics window.

# You should now be able to rotate the points in 3-d by dragging on them with the left mouse button pressed. You will also be able to zoom in and out by dragging vertically with the right mouse button pressed. Dragging with the middle mouse button pressed will let you vary the amount of perspective usind in the plot.

# To make it easier to orient yourself in the plot we'll add a base area to the plot and drop vertical lines from each of the points to the base. You can do this as follows.

xlims = range(trees[,1])
ylims = range(trees[,2])
zlims = range(trees[,3])

xlims = range(elevation2[,1])
ylims = range(elevation2[,2])
zlims = range(elevation2[,3])

bot = min(zlims[1]) - diff(zlims)/20

rgl.quads(xlims[c(1,2,2,1)],
          rep(bot, 4),
          ylims[c(1,1,2,2)],
          col = "gray")

for(i in 1:nrow(elevation2)) {
  rgl.lines(rep(elevation2[i,1],2),
            c(elevation2[i,3], bot),
            rep(elevation2[i,2], 2),
            color = "white")
}

# Finally, we'll spin the points by programmatically varying the viewpoint. You can do this as follows.

for(i in seq(0, 3 * 360, by = 1)) {
  rgl.viewpoint(theta = i, phi = 0)
}

# This rotation should give you some insight into the structure of the points in 3-d. (Try varying the stepsize - e.g. use by=1 - and changing the number of revolutions from 3 to some larger or smaller value).

# Simple Surface Visualisation

# As a second example of visualisation, we look at a simple mathematical function -- in this case f(x,y) = x^2 - y^2.

# We can define the function and generate its values over an x/y grid as follows.

f = function(x, y) {
  (x^2 - y^2)/6
}

x = seq(-3, 3, length = 21)
class(x)
y = x
class(y)
z = outer(x, y, f)
class(z) # matrix
dim(z) # 21 x 21

elevation.df <- data.frame(x = HA$lon,
                           y = HA$lat, 
                           z = HA$a)
str(elevation.df)

minX <- min(elevation.df$x, na.rm = TRUE)
maxX <- max(elevation.df$x, na.rm = TRUE)
minY <- min(elevation.df$y, na.rm = TRUE)
maxY <- max(elevation.df$y, na.rm = TRUE)

cbind(minX, maxX, minY, maxY)

elevation.loess <- loess(z ~ x*y, data = elevation.df, degree = 2, span = 0.25)
class(elevation.loess) # loess
names(elevation.loess)


steps <- 100
x <- seq(minX, maxX, length.out = steps)
y <- seq(minY, maxY, length.out = steps)


elevation.fit <- expand.grid(list(x = x, y = y))
#z <- predict(elevation.loess, newdata = elevation.fit)
#elevation.fit$Altitude <- as.numeric(z)
fun <- function(x, y) {predict(elevation.loess, newdata = elevation.fit)}
z = outer(x, y, fun)
class(z)

# To view the surface we again set up the lighting and then use the rgl.surface function to display it. In this case we'll draw a smooth version of the surface and superimpose the grid on it.

rgl.clear()
rgl.clear("lights")
rgl.light(theta = 0, phi = 90)

reggrid <- interp(HA$lon, HA$lat, HA$a, linear = TRUE, extrap = FALSE, duplicate = "user", 
                  dupfun = max)

rgl.surface(reggrid$y, reggrid$x, reggrid$z, color="seagreen", smooth=TRUE,
            specular = "#444444",
            ambient="#555555",
            front = "fill",
            back = "fill")

rgl.surface(reggrid$y, reggrid$x, reggrid$z + 0.01, color="black", smooth=TRUE,
            specular = "#000000",
            ambient="#555555",
            front = "line")

# Again, rotation should you get a better feel for the shape of the surface.

# Visualising Terrain

# As a final example, lets look at a digital elevation model of Norfolk Island. This model was built as part of a Master's student project to study rainfall on the island.

# You can load up the data for the model as follows

source("http://www.stat.auckland.ac.nz/~ihaka/120/Data/ni-smoothed.R")
class(smoothed) # matrix
dim(smoothed) # 201 x 201
heights = smoothed

# This reads in the island heights over a grid of x/y locations. Now we'll plot them as a surface, this time using "realistic" terrain colours. First we set up the lighting

rgl.clear()
rgl.clear("lights")
rgl.light(theta=0,phi=45)

# Next we set the colours for each "facet" of the grid and finally plot the surface.

n <- 40 # not set in original example - trial and error?
ncolors = 100
colorlut = terrain.colors(ncolors)
colorlut[1] = "steelblue"
#xg = seq(xlim[1], xlim[2], length = n)
#yg = seq(ylim[1], ylim[2], length = n)
xg = seq(minX, maxX, length = n)
yg = seq(minY, maxY, length = n)
#ymax = max(heights)
#ymin = min(heights)
ymax = max(reggrid$z)
ymin = min(reggrid$z)
col = colorlut[1 + (ncolors - 1) * (reggrid$z - ymin)/(ymax - ymin)]

#rgl.surface(yg, xg, heights, color=col, smooth=TRUE, specular="#000000")

rgl.surface(yg, xg, reggrid$z, color=col, smooth=TRUE, specular="#000000")

rgl.surface(yg, xg, reggrid$z, color=col, smooth=TRUE)

# There is also a data set called ni-unsmoothed.R which defines a variable called unsmoothed. This data set contains the heights of the island as read off a contour map. The smoothed data was produced by applying a (stochastic) smoothing technique to the unsmoothed heights.

# What You Hand In

# This lab is just intended to show you that advanced visualision techniques are really not very scary or hard. Hopefully, in the next couple of years we'll be able to provide free and easy access to these (and more) techniques in R.

# Just hand in a short description of what you did and saw.
