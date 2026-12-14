# http://stackoverflow.com/questions/13910161/how-to-get-geotiff-image
# how to get geotiff image

# I want to have a Geotiff image in R.How can I do that? Following is a simple example.
# I want to have the produced plot in Geotiff format.

library(sp)
require(gstat)

data(meuse)
str(meuse)
coordinates(meuse) = ~ x + y
data(meuse.grid)
gridded(meuse.grid) = ~ x + y
m <- vgm(.59, "Sph", 874, .04)
# ordinary kriging:
x <- krige(log(zinc) ~ 1, meuse, meuse.grid, model = m)
spplot(x["var1.pred"], main = "ordinary kriging predictions")

# Convert your SpatialPixelsDataFrame to a raster and write it:
  
require(raster)
r <- raster(x["var1.pred"])
plot(r) # The plot is optional
writeRaster(r,"r.tiff","GTiff")

# Write the SpatialPixelsDataFrame directly to a raster format using rgdal, which provides bindings to GDAL.
# There are many things you can do with GDAL, such as reading and/or writing a wide range of raster formats, 
# pixel types, do coordinate transformations, support multiple bands, etc.

require(rgdal)
writeGDAL(x["var1.pred"], "var1_pred.tif")
