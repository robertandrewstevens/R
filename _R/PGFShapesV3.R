require(shapefiles)

setwd("C:\\Data\\PremierShapeFiles")

shapefile <- read.shapefile("Premier Grain Farms-Baer Farm-North-boundary_1")
str(shapefile)
names(shapefile)
shapefile$shp
shapefile$shx
shapefile$dbf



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

library(ggmap)

shapeDim <- function(shapefiles) {
  for(i in 1:length(shapefiles)) {
    shape.data <- read.csv(shape.list[i])
    names(shape.data) <- c("Line","ID", "Longitude", "Latitude")
    # plot each field
    png(paste(i, "-", shape.list[i], ".png", sep=""))
    print(qplot(Longitude, Latitude, geom="point", data=shape.data, size=I(2)) +
      geom_path(aes(x=Longitude, y=Latitude), data=shape.data, color='red') +
      coord_equal() +
      opts(title = paste(i, shape.list[i]))
    )
    dev.off()
    # find min/max lon/lat and save
    xMin <- min(shape.data$Longitude, na.rm = TRUE)
    xMax <- max(shape.data$Longitude, na.rm = TRUE)
    yMin <- min(shape.data$Latitude, na.rm = TRUE)
    yMax <- max(shape.data$Latitude, na.rm = TRUE)
    FieldData <- data.frame(i, xMin, xMax, yMin, yMax, shapefiles[i])
    if (i == 1) FieldDF <- FieldData
    else FieldDF <- rbind(FieldDF, FieldData)
  }
  names(FieldDF) <- c("Field", "x1", "x2", "y1", "y2", "Notes")
  FieldDF
}

shape.list <- list.files(pattern = "*.csv")
length(shape.list)
PGFShapes <- shapeDim(shape.list)
PGFShapes
str(PGFShapes)
write.csv(PGFShapes, "PGFShapes.csv")

# leftovers


shape.list
i <- 4  # change i from 1 to 4 to avoid typing
shape.list[i]
shape.data <- read.csv(shape.list[i])

str(shape.data)

names(shape.data) <- c("Line","ID", "Longitude", "Latitude")

str(shape.data)

CenterX <- (max(shape.data$Longitude, na.rm = TRUE) + min(shape.data$Longitude, na.rm = TRUE))/2
CenterY <- (max(shape.data$Latitude, na.rm = TRUE) + min(shape.data$Latitude, na.rm = TRUE))/2
Center <- c(lon=CenterX, lat=CenterY)
Center

map <- get_googlemap(Center, zoom=15, maptype='hybrid')
ggmap(map) +
  geom_path(aes(x=Longitude, y=Latitude), data=shape.data, color='red') +
  opts(title = shape.list[i])


# go back and determine max/min Lon/Lat

shape.list <- list.files(pattern = "*.csv")
i <- 4  # change i from 1 to 4 to avoid typing
shape.list[i]
shape.data <- read.csv(shape.list[i])
names(shape.data) <- c("Line","ID", "Longitude", "Latitude")
max(shape.data$Longitude, na.rm = TRUE)
min(shape.data$Longitude, na.rm = TRUE)
max(shape.data$Latitude, na.rm = TRUE)
min(shape.data$Latitude, na.rm = TRUE)
