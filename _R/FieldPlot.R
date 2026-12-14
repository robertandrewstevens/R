# FieldPlot.R
# An R script to plot the fields in a shape file (cvs format)
# by Robert A. Stevens 2013


# Working directory
setwd("C:\\Users\\rs62172\\My Documents\\sandbox\\tmp");

# "geofence" around fields
ShapeFileDim <- "KastensShapes.csv" # Kastens shape file dimensions
#ShapeFileDim <- "PGFShapes.csv" # Premier Grain Farm shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)
str(fieldData)

library(ggplot2)    # Required for plot routines
library(maps)       # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(gridExtra)  # Required for text boxes

# Example
# http://docs.ggplot2.org/0.9.3/geom_rect.html

df <- data.frame(
  x = sample(10, 20, replace = TRUE),
  y = sample(10, 20, replace = TRUE)
)
df
ggplot(df, aes(xmin = x, xmax = x + 1, ymin = y, ymax = y + 2)) +
  geom_rect()

# try with shapefile data
ggplot(fieldData, aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2)) +
  geom_rect()


p <- ggplot(fieldData, aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2)) +
  geom_rect() +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  opts(title = "Kastens fields based on rectangle around shapefile coordinates")
p
    
png("Kastensfields.png", width=1024, height=768)
print(p)
dev.off()
    
# this doesn't work
library(ggmap)
p <- ggmap(fieldData, aes(xmin = x1, xmax = x2, ymin = y1, ymax = y2)) +
  geom_rect() +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  opts(title = "Kastens fields based on rectangle around shapefile coordinates")
p