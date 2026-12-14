
library(raster)
setwd("~")
x <- "GMIL15_BARLEYN_YIELD.TIF"
#plot(raster(x), add=TRUE, legend=FALSE)

# http://stackoverflow.com/questions/16803503/reading-a-tif-file-in-r

library(raster)
str_name <- 'GMIL15_BARLEYN_YIELD.TIF' 
imported_raster <- raster(str_name)
dim(imported_raster)
head(imported_raster)
summary(imported_raster)
imported_raster[imported_raster == -9999] <- NA 
summary(imported_raster)

plot(imported_raster)
