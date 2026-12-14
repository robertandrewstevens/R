# Package 'shapefiles'
# 06/02/15

library(shapefiles)

# Examples

#Read entire shapefile

setwd("~/COPBR_Test/Premier")
shapefile <- read.shapefile("Premier Grain Farms-Yordy Farm-Yordy-boundary_1")

#Write entire shapefile
write.shapefile(shapefile, "temp", T)

#Read shp, shx, or dbf file
dbf <- read.dbf("Premier Grain Farms-Yordy Farm-Yordy-boundary_1.dbf")

#Write shp, shx, or dbf file
write.dbf(dbf, "Premier Grain Farms-Yordy Farm-Yordy-boundary_1.dbf", T)

#Calculate header (to clean up GeoMedia shapefile exports)
shapefile <- calc.header(shapefile)
# Error in shapefile$shp$shp[, 2] : incorrect number of dimensions
# need this???

#Add the X and Y coordinates to the dbf list of the shapefile list object
shapefile <- add.xy(shapefile)
# Error in add.xy(shapefile) : Must be point shapefile
# need this???

#Scale the shapefile by scale.factor
shapefile <- scaleXY(shapefile, scale.factor)
# Error in scaleXY(shapefile, scale.factor) : 
#   object 'scale.factor' not found
# need this?

#Samples of using the convert.to.shapefile function to write out simple shapefiles
#from basic R data.frames

#Point
dd <- data.frame(Id = c(1, 2), X = c(3, 5), Y = c(9, 6))
ddTable <- data.frame(Id = c(1,2), Name = c("Item1", "Item2"))
ddShapefile <- convert.to.shapefile(dd, ddTable, "Id", 1)
write.shapefile(ddShapefile, "~/COPBR_Test/Premier/testPoint", arcgis = TRUE)

#PolyLine
dd <- data.frame(Id=c(1, 1, 1, 2, 2, 2), X = c(3, 5, 8, 6, 7, 8), Y = c(9, 8, 3, 6, 7, 4))
ddTable <- data.frame(Id = c(1, 2), Name = c("Item1", "Item2"))
ddShapefile <- convert.to.shapefile(dd, ddTable, "Id", 3)
write.shapefile(ddShapefile, "~/COPBR_Test/Premier/testPolyLine", arcgis = TRUE)

#Polygon
dd <- data.frame(Id = c(1,1,1,1,2,2,2,2), X = c(3, 5, 8, 3, 6, 7, 8, 6), Y = c(9, 8, 3, 9, 6, 7, 4, 6))
ddTable <- data.frame(Id = c(1, 2),Name = c("Item1", "Item2"))
ddShapefile <- convert.to.shapefile(dd, ddTable, "Id", 5)
write.shapefile(ddShapefile, "~/COPBR_Test/Premier/testPolygon", arcgis = TRUE)

#Convert to list of shapes
ddAsList <- by(dd, dd$Id, function(x) x)

#Convert to data.frame
dd <- do.call(rbind, ddAsList)

#Read in shp file and convert to simple format
shpTest <- read.shp("~/COPBR_Test/Premier/testPolygon.shp")
simpleShpFormat <- convert.to.simple(shpTest)
simpleShpFormat <- change.id(simpleShpFormat, c("a", "b"))
simpleAsList <- by(simpleShpFormat, simpleShpFormat[ , 1], function(x) x)
backToShape <- convert.to.shapefile(simpleShpFormat,
                                    data.frame(index = c("a", "b")), "index", 5)
write.shapefile(backToShape, "~/COPBR_Test/Premier/test", arcgis = TRUE)

#Polyline simplification with dp algorithm
x <- c(5, 3, 4, 1, 8, 9, 10, 11)
y <- c(6, 4, 2, 1, 1, 5,  2,  3)
points <- list(x = x, y = y)
plot(points, type = "l")
simpleLine <- dp(points, 2)
lines(simpleLine, type = "l", col = "blue")
