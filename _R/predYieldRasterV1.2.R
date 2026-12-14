library(rgdal)
library(raster)

#setwd("~/COPBR_Test/")
getwd()

# barley files
setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Neubrandenburg/Yield_BARLEY_delivered_08July16/Yield_BARLEY")
list.files(pattern = "*.TIF")

field <- raster("GMIL16_BARLEY_2052_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_BARLEY_2111_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_BARLEY_2112_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)



# canola files
setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Neubrandenburg/Yield_CANOLA_delivered_15July16/Yield_CANOLA")
list.files(pattern = "*.TIF")


field <- raster("GMIL16_CANOLA1033_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_CANOLA2091_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_CANOLA210_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)


# Wheat files
setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Neubrandenburg/Yield_WHEAT_delivered_24July16/Yield_WHEAT")
list.files(pattern = "*.TIF")

field <- raster("GMIL16_WHEAT207_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_WHEAT2011_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)


field <- raster("GMIL16_WHEAT2051_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)


field <- raster("GMIL16_WHEAT2061_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)

field <- raster("GMIL16_WHEAT2062_YIELD.TIF")
plot(field)
field[field == 0] <- NA
plot(field)
(minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE))
(maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE))
field[field < minY] <- minY
field[field > maxY] <- maxY
plot(field)
