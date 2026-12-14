library(rgdal)
library(raster)

setwd("~/COPBR_Test/")
getwd()


field <- raster("GMIL16_WHEAT207_YIELD.TIF")
cellStats(field, stat='max', na.rm = TRUE) # 4.3681
plot(field)
field
field[field < 2] <- 2
plot(field)

field <- raster("GMIL16_WHEAT2011_YIELD.TIF")
cellStats(field, stat='max', na.rm = TRUE) # 4.927539
plot(field)
field
field[field < 2] <- 2
plot(field)


field <- raster("GMIL16_WHEAT2051_YIELD.TIF")
cellStats(field, stat='max', na.rm = TRUE) # 4.607016
plot(field)
field
field[field < 2] <- 2
plot(field)


field <- raster("GMIL16_WHEAT2061_YIELD.TIF")
cellStats(field, stat='max', na.rm = TRUE) # 4.607016
plot(field)
field
field[field < 2] <- 2
plot(field)

field <- raster("GMIL16_WHEAT2062_YIELD.TIF")
cellStats(field, stat='max', na.rm = TRUE) # 4.607016
plot(field)
field
field[field < 2] <- 2
plot(field)
