library(rgdal)
library(raster)

setwd("~/COPBR_Test/")
getwd()


field <- raster("GMIL16_CANOLA1033_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)

field <- raster("GMIL16_CANOLA210_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL16_CANOLA2091_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)
