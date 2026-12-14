library(rgdal)
library(raster)
#library(jpeg)

#setwd("~/COPBR_Test/")
getwd()

# barley files
#setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Neubrandenburg/Yield_BARLEY_delivered_08July16/Yield_BARLEY")
#setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Sugar/Yield_Sugarcane_29037/FractionMasks_Sugarcane")
setwd("//iso19prod/IntelligentCombine/Predictive_Maps/2016_Maps/Sugar/Yield_Sugarcane_29037/Yield_Sugarcane")
fileList <- list.files(pattern = "*.TIF")
fileList

for(i in seq_along(fileList)) {
  field <- raster(fileList[i])
  plot(field)
  field[field == 0] <- NA
  plot(field)
  minY <- quantile(field, probs = c(0.025), type = 7, names = FALSE)
  maxY <- quantile(field, probs = c(0.975), type = 7, names = FALSE)
  field[field < minY] <- minY
  field[field > maxY] <- maxY
  fileName <- gsub(".TIF", ".png", fileList[i])
  png(fileName, width = 11, height = 8.5, units="in", res = 600)
  plot(field)
  dev.off()
}
