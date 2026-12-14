library(sp)
library(raster)
library(rgdal)
library(rgeos)
library(ggplot2)

##########

###modify file location###
tractor1 = read.csv("C:\\Users/lh82569/Documents/tractorold1stfolder2ndfile2.csv", sep = ",", header = T)
attach(tractor1)

#####ggplot convex hull, basic
df <- data.frame(x = Longitude, y = Latitude) 
hull <- df[chull(df$x, df$y), ]
p <- ggplot(df, aes(x,y)) + geom_point() + geom_polygon(data = hull, fill = NA, color = "grey50")
p


p <- ggplot(df, aes(df[,1],df[,2])) + geom_point() 
p + geom_polygon(data = hull, fill = NA, color = "green")
p