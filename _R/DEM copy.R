
library(sp)
library(raster)
library(rgdal)
library(FedData)

setwd("~/DEM")



#elevfn <- "ned19_n41x75_w088x75_il_kaneco_2008.img"  
#plot(elevfn)

## Importing SpatialPixels (raster) files
#help(raster)
elev <- raster("ned19_n41x75_w088x75_il_kaneco_2008.img")
elev
dim(elev)
class(elev)

plot(elev)
plot(elev, xlim = c(-88.75019, -88.49981), ylim = c(41.49981, 41.75019))
plot(elev, xlim = c(-88.7, -88.4), ylim = c(41.7, 41.8))
plot(elev, xlim = c(-88.60, -88.5), ylim = c(41.72, 41.75))
plot(elev, xlim = c(-88.60, -88.5), ylim = c(41.73, 41.74))
plot(elev, xlim = c(-88.60, -88.5), ylim = c(41.71, 41.76))
plot(elev, xlim = c(-88.60, -88.5), ylim = c(41.72, 41.76))

plot(elev, xlim = c(-88.62, -88.48), ylim = c(41.72, 41.76))
plot(elev, xlim = c(-88.61, -88.49), ylim = c(41.72, 41.76))

plot(elev, xlim = c(-88.61, -88.49), ylim = c(41.72, 41.75))

plot(elev, xlim = c(-88.6, -88.5), ylim = c(41.72, 41.75))
plot(elev, xlim = c(-88.6, -88.5), ylim = c(41.725, 41.745))
plot(elev, xlim = c(-88.6, -88.5), ylim = c(41.72, 41.76))

# NW 41.637256, -88.689709
# NE 41.636486, -88.617268
# SE 41.595932, -88.617096
# SW 41.596574, -88.689194

center <- c((-88.689709 + -88.617268)/2, (41.596574 + 41.637256)/2)
center

plot(elev, xlim = c(-88.689709, -88.617268), ylim = c(41.596574, 41.637256))

## Importing a raster  stack
help(stack)
rstack <- stack("SpatialData/uintaN_elevm.img", "SpatialData/uintaN_fnf.img")
rstack
dim(rstack)
class(rstack)

## Exporting a raster  
help(writeRaster)
writeRaster(rstack, filename="Outfolder/rstack1.img")

# Add integer datatype and notice size of file
writeRaster(rstack, filename="Outfolder/rstack2.img", datatype="INT1U",
            overwrite=TRUE)

# http://rpackages.ianhowson.com/rforge/raster/man/xyFromCell.html
r <- raster()
r
xFromCol(r, c(1, 120, 180))
yFromRow(r, 90)
xyFromCell(r, 10000)
xyFromCell(r, c(0, 1, 32581, ncell(r), ncell(r)+1))

#using a file from disk
r <- raster(system.file("external/test.grd", package="raster"))
r
cellFromXY(r, c(180000, 330000))
#xy for corners of a raster:
xyFromCell(r, c(1, ncol(r), ncell(r)-ncol(r)+1, ncell(r)))

xyFromCell(r, c(1, ncol(r), ncell(r)-ncol(r)+1, ncell(r)))

box <- c(-88.689709, -88.617268, 41.596574, 41.637256)
box
xyFromCell(r, box)

#               x             y
#[1,] 7.378698e+20 -7.378698e+20
#[2,] 7.378698e+20 -7.378698e+20
#[3,] 1.800200e+05  3.339800e+05
#[4,] 1.800200e+05  3.339800e+05

cellFromXY(r, cbind(c(0.5, 5), c(15, 88)))
cellFromXY(r, cbind(c(-88.689709, 41.596574), c(-88.617268, 41.637256)))



# NW 41.637256, -88.689709
# NE 41.636486, -88.617268
# SE 41.595932, -88.617096
# SW 41.596574, -88.689194

colFromX(r, 41.595932)
colFromX(r, 41.637256)

rowFromY(r, -88.689709)
rowFromY(r, -88.617096)

cellFromXY(r, cbind(c(-88.689709, 41.596574), c(-88.617268, 41.637256)))


vepPolygon <- polygon_from_extent(extent(1.800200e+05, 7.378698e+20, -7.378698e+20, 3.339800e+05),
                                  proj4string = "+proj=utm +datum=NAD83 +zone=12")

vepPolygon <- polygon_from_extent(extent(7, 10, 7, 10),
                                  proj4string = "+proj=utm +datum=NAD83 +zone=12")

vepPolygon <- polygon_from_extent(extent(7, 10, 7, 10),
                                  proj4string = "+proj=utm +datum=NAD83 +zone=12")

NED <- get_ned(template = vepPolygon, label = "VEPIIN")
plot(NED)

# http://stackoverflow.com/questions/21829560/how-to-find-the-4-coordinates-lat-long-of-a-pixel-cell-in-a-global-file
file <- readBin("ID2r1-AMSRE-ML2010001A.v03.06H", integer(), size=2,  n=586*1383, signed=T)
m = matrix(data=file,ncol=1383,nrow=586,byrow=TRUE)
r <- raster(m, xmn=-180, xmx=180, ymn=-90, ymx=90)

# c(-88.689709, 41.596574), c(-88.617268, 41.637256)
ext <- extent(-88.689709, -88.617268, 41.596574, 41.637256)
ext
class(ext)

vepPolygon <- polygon_from_extent(ext, proj4string = "+proj=utm +datum=NAD83 +zone=12")

NED <- get_ned(template = vepPolygon, label = "VEPIIN")
plot(NED)

setwd("~/DEM1")



elev <- raster("16TCM525140_201104_0x3000m_4B_1.jpg")
elev
dim(elev)
class(elev)

plot(elev)
summary(elev)
xmin(elev)
#p <- projectRaster(elev, crs="+proj=longlat +datum=WGS84", method='ngb')


library(ggmap)


x <- c(-88.689709, -88.617268, -88.617096, -88.689194)
y <- c(41.637256, 41.636486, 41.595932, 41.596574)

minX <- min(x)
maxX <- max(x)
minY <- min(y)
maxY <- max(y)

cbind(minX, maxX, minY, maxY)

mapLon <- (minX + maxX)/2
mapLat <- (minY + maxY)/2

cat("The location is:\n")
(revgeocode(c(mapLon, mapLat)))
# "1843 Irene Rd, Sandwich, IL 60548, USA"

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 13, maptype = 'satellite')
plot(map)

plotTitle <- "1843 Irene Rd, Sandwich, IL 60548, USA"
ggmap(map) + 
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 



setwd("~/DEM2")

elev <- raster("16TCM630080_201103_0x3000m_4B_1.jpg")
elev
dim(elev)
class(elev)

plot(elev)


setwd("~/DEM3")

elev <- raster("ned30m41088.tif")
elev # +proj=utm +zone=16 +datum=NAD83 +units=m +no_defs +ellps=GRS80 +towgs84=0,0,0 
     # change to lat/lon?
dim(elev)
class(elev)

plot(elev)
#plot(elev, xlim = c(-88.68971, -88.6171 ), ylim = c(41.59593, 41.63726))

e <- extent(-88.68971, -88.6171, 41.59593, 41.63726)
class(e)
elev2 <- extract(elev, e)
elev2
plot(extract(elev, e))

library(raster)
library(rgdal) # for spTransform

# Create data
#r <- raster(ncols=100, nrows=100)
#r[] <- runif(ncell(r))
#crs(r) <- "+proj=lcc +lat_1=48 +lat_2=33 +lon_0=-100 +ellps=WGS84"
projection(elev)

# Convert raster to SpatialPointsDataFrame
elev.pts <- rasterToPoints(elev, spatial = TRUE)
proj4string(elev.pts)

# reproject sp object
geo.prj <- "+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0" 
elev.pts <- spTransform(elev.pts, CRS(geo.prj)) 
proj4string(elev.pts) # "+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0"

# Assign coordinates to @data slot, display first 6 rows of data.frame
elev.pts@data <- data.frame(elev.pts@data, 
                            lon = coordinates(elev.pts)[ ,1],
                            lat = coordinates(elev.pts)[ ,2])                         
head(elev.pts@data)
class(elev.pts)
class(elev.pts@data)

#plot(elev.pts)
#plot(elev.pts, xlim = c(-88.68971, -88.6171 ), ylim = c(41.59593, 41.63726))


# try subsetting elev.pts@data and then convert to raster for plotting?

min(elev.pts@data$lon) # -89.03084
max(elev.pts@data$lon) # -87.9845
min(elev.pts@data$lat) # 40.98706
max(elev.pts@data$lat) # 42.01323

elev.pts.df <- subset(elev.pts@data, lon >= -88.68971 &
                                     lon <= -88.6171  &
                                     lat >= 41.59593  &
                                     lat <= 41.63726  )

min(elev.pts.df$lon) # -88.68971
max(elev.pts.df$lon) # -88.6171
min(elev.pts.df$lat) # 41.59593
max(elev.pts.df$lat) # 41.63726

# http://gis.stackexchange.com/questions/20018/how-can-i-convert-data-in-the-form-of-lat-lon-value-into-a-raster-file-using-r

# pts <- read.table("file.csv",......)

library(sp)
library(rgdal)
coordinates(elev.pts.df) <- ~ lon + lat

proj4string(elev.pts.df) <- CRS("+init=epsg:4326") # set it to lat-long
pts <- spTransform(elev.pts.df, CRS("+proj=utm +zone=16 +datum=NAD83 +units=m +no_defs +ellps=GRS80 +towgs84=0,0,0"))

gridded(pts) <- TRUE
  
r <- raster(pts)
projection(r) <- CRS("+proj=utm +zone=16 +datum=NAD83 +units=m +no_defs +ellps=GRS80 +towgs84=0,0,0")

plot(r)

writeRaster(r, "pts.tif", overwrite = TRUE) # write it as a geoTIFF



