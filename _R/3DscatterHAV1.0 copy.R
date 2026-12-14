https://epijim.uk/code/3Dscatter/
  
# 3D scatter plot in R

# 3D scatter plot

# Just need x, y and z in that order.

library(rgl)

attach(plotdata) # Error in attach(plotdata) : object 'plotdata' not found
plot3d(latitude, longitude, altitude, col = "red", size = 1) 
detach(plotdata)

setwd("~/")
HA <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE)

with(HA, plot3d(lat, lon, a, col = "red", size = 1))
with(HA, plot3d(lat, lon, a, col = rainbow(1000), size = 1))


# On a mac, an XQuartz window will open up with the plot.


# 3D density / contour map

# And a density/contour plot. The data here is 2004 Tompkins scores for all the colleges at Cambridge against 2013 scores. As you can see, this graph isn't that useful for looking at x vs. y.

# Get the data
#require(RCurl)  # this is due to an issue with https, R and github
#data <- getURL("https://gist.githubusercontent.com/epijim/8819934/raw/6c76df80eb095065a9ce0fa4b8f94410ad528fed/college_data.csv")

data <- "college_data.csv"
data <- read.csv(data, stringsAsFactors = FALSE, header = TRUE)

# Required libraries
library(rgl) # plots it
library(MASS) # derives the z axis

# Open graph
rgl.open()

str(data)

# Get the z axis
fit <- data[ , c("Tompkin_1997", "Tompkin_2013")]
fit <- na.omit(fit)
fit <- kde2d(fit$Tompkin_1997,fit$Tompkin_2013)

fit <- kde2d(HA$lon, HA$lat, n = 25)
class(fit) # list
names(fit) # "x" "y" "z"
class(fit$x) # numeric
class(fit$y) # numeric
class(fit$z) # matrix
dim(fit$z) # 25 x 25
image(fit$z)
summary(as.vector(fit$z))

#eps <- 2500
#fit2$z <- fit$z
fit2$z <- fit$z/max(fit$z, rm.na = TRUE)
eps <- 0.01
fit2$z[fit2$z <= eps] <- NA
image(fit2$z)

# Plot it
#rgl.surface(fit$x, fit$y, 5000*fit$z)
rgl.surface(fit$x, fit$y, fit$z)

library(misc3d)
with(quakes, {
  d <- kde3d(long, lat, -depth, n = 40)
  contour3d(d$d, exp(-12), d$x/22, d$y/28, d$z/640,
            color = "green", color2 = "gray", scale=FALSE,
            engine = "standard")
})

d <- with(HA, kde3d(lon, lat, a, n = 25))
class(d) # list
names(d)
summary(d$d)

with(d, contour3d(d, exp(-12), x, y, z,
                  color = "green", color2 = "gray", scale = FALSE,
                  engine = "standard"))

with(d, rgl.surface(x, y, d))

par3d(zoom = 0.5)

# Animate it
M <- par3d("userMatrix")
play3d(par3dinterp(userMatrix = list(M, rotate3d(M, pi/2, 1, 0, 0),
                                        rotate3d(M, pi/2, 0, 1, 0))), duration = 5)
  
  