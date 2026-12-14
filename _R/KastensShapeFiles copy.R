library(ggplot2) # required for plot routines
library(ggmap) # use for making Google Earth type maps outside JD firewall
library(maps) # required for correct Lon/Lat projections for ggplot2 coord_map()

# list files in working directory with 'shp' extension
list.files(pattern = "*.shp")

Shape2csv <- function(shapefile) {
  # include ".shp" in shapefile name
  require(shapefiles)
  ShapeData <- read.shp(shapefile)
  SimpleShpFormat <- convert.to.simple(ShapeData)
  # replace "shp" with "csv" for output file name extension
  OutputName <- gsub("shp", "csv", shapefile)
  print(OutputName)
  write.csv(SimpleShpFormat, OutputName)
}

shp.list <- list.files(pattern = "*.shp")
str(shp.list)

for(i in 1:length(shp.list)) {
  Shape2csv(shp.list[i])
}

CropZoneBoundaries <- read.csv("CropZoneBoundaries.csv")
FieldBoundaries <- read.csv("FieldBoundaries.csv")

str(CropZoneBoundaries)
str(FieldBoundaries)

names(CropZoneBoundaries) <- c("Row", "FieldID", "Longitude", "Latitude")
names(FieldBoundaries) <- c("Row", "FieldID", "Longitude", "Latitude")

qplot(Longitude, Latitude, geom="point", size=I(1), data=CropZoneBoundaries) + 
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') +  
  coord_map()
qplot(Longitude, Latitude, geom="point", size=I(1), data=FieldBoundaries) + 
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') +  
  coord_map()

length(unique(CropZoneBoundaries$FieldID))
length(unique(FieldBoundaries$FieldID))
max(CropZoneBoundaries$FieldID)
max(FieldBoundaries$FieldID)

# Pick CropZoneBoundaries since it has the most fields and least chance of missing a field

plot.Shape.Field <- function(FieldDF) {
  for (i in 1:length(unique(FieldDF$FieldID))) {
    PlotData <- FieldDF[FieldDF$FieldID == i, ]
    if(sum(complete.cases(PlotData$Longitude, PlotData$Latitude)) != 0) {
      png(paste("KastensField-", i, ".png", sep=""))
      print(qplot(Longitude, Latitude, geom="point", data=PlotData, size=I(2)) +
        geom_path() +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste("Kastens Field", i))
      )
      dev.off()
    }
  }
}

plot.Shape.Field(CropZoneBoundaries)
plot.Shape.Field(FieldBoundaries)

shapeDim <- function(shapefiles) {
  for(i in 1:length(unique(shapefiles$FieldID))) {
    shape.data <- shapefiles[shapefiles$FieldID == i, ]
    names(shape.data) <- c("Line","ID", "Longitude", "Latitude")
    # find min/max lon/lat and save
    xMin <- min(shape.data$Longitude, na.rm = TRUE)
    xMax <- max(shape.data$Longitude, na.rm = TRUE)
    yMin <- min(shape.data$Latitude, na.rm = TRUE)
    yMax <- max(shape.data$Latitude, na.rm = TRUE)
    FieldData <- data.frame(i, xMin, xMax, yMin, yMax)
    if (i == 1) FieldDF <- FieldData
    else FieldDF <- rbind(FieldDF, FieldData)
  }
  names(FieldDF) <- c("Field", "x1", "x2", "y1", "y2")
  FieldDF
}

Shapes <- shapeDim(CropZoneBoundaries)
Shapes
str(Shapes)
write.csv(Shapes, "KastensShapes.csv")


# merge shapefile boundries with "KastensShapes.csv" to show names on plots

CropZoneBoundaries <- read.csv("CropZoneBoundaries.csv")
names(CropZoneBoundaries) <- c("Row", "FieldID", "Longitude", "Latitude")
Shapes <- read.csv("KastensShapes.csv")

plot.Shape.Field <- function(FieldDF, ShapeNames) {
  for (i in 1:length(unique(FieldDF$FieldID))) {
    PlotData <- FieldDF[FieldDF$FieldID == i, ]
    if(sum(complete.cases(PlotData$Longitude, PlotData$Latitude)) != 0) {
      png(paste("KastensField-", i, ".png", sep=""))
      print(qplot(Longitude, Latitude, geom="point", data=PlotData, size=I(2)) +
        geom_path() +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste("Kastens Field", i, ShapeNames$Notes[i]))
      )
      dev.off()
    }
  }
}

plot.Shape.Field(CropZoneBoundaries, Shapes)

