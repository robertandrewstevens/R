library(raster)

setwd("~/COPBR_Test/")

field <- raster("GMIL15_BARLEYN_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)

field <- raster("GMIL15_BARLEYS_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_WHEAT1999_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)

field <- raster("GMIL15_WHEAT2019_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_CANOLA_YIELD.TIF")  # 3, 4, 5 & 6 merged
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_CANOLA_YIELD2004.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_CANOLA_YIELD2005.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_CANOLA_YIELD2013.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_CANOLA_YIELD2018.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)



field <- raster("GMIL15_WHEAT2006_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)


field <- raster("GMIL15_WHEAT2009_YIELD.TIF")
plot(field)
field
field[field < 0] <- NA
plot(field)

