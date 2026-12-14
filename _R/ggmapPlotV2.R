# ggmapPlotV2.R
# Plot MGDL data using ggmap to show ground behind the data
# by Linna Henry and Marissa Vossoughi (edited by Robert A. Stevens, 2/27/14)

library(ggplot2)
library(ggmap)

# Change the following line to your directory
#setwd("C:\\Users\\rs62172\\Documents\\Premier\\")
#setwd("//FWAGNAS01-PHYS/jdtic_data/MGDL/Premier2013Filtered/Unit1")
#setwd("//FWAGNAS01-PHYS/jdtic_data/MGDL/Premier2013Filtered/Unit2")
setwd("//FWAGNAS01-PHYS/jdtic_data/MGDL/Premier2013Filtered/Unit3")

# Add footer
sourceText <- "Premier Data 2013"
scriptName <- "Script: ggmapPlotV2.R"
author <- "LHenry,MVossoughi"
footnote <- paste(sourceText, scriptName, format(Sys.time(), "%d %b %Y"), author, sep=" / ")

makeFootnote <- function(footnoteText = format(Sys.time(), "%d %b %Y"), size = 0.7, color= grey(0.5)) {
  require(grid)
  pushViewport(viewport())
  grid.text(label= footnoteText ,
            x = unit(1,"npc") - unit(2, "mm"),
            y = unit(2, "mm"),
            just = c("right", "bottom"),
            gp = gpar(cex = size, col = color))
  popViewport()
}

filelist <- list.files(pattern = "*.csv")
filelist

# test with first file

filename <- filelist[1]
# read the variable names on line 3
varName <- read.csv(filename, header = FALSE, skip = 2, nrows = 1, as.is = TRUE)
# read the variable units on line 5
varUnit <- read.csv(filename, header = FALSE, skip = 4, nrows = 1, as.is = TRUE)
# read in the data starting on line 31
filedata <- read.csv(filename, header = FALSE, skip = 30, as.is = TRUE)
dim(filedata)
varName[1:3]
varName[1] <- "Index"
varName[2] <- "Counter" # just made that up
names(filedata) <- varName

filedata <- within(filedata, {
  Longitude <- GPSLongitude_SF
  Latitude <- GPSLatitude_SF
  Combine <- substr(filename, 13, 13)
})

#mapLon <- mean(filedata$Longitude, na.rm = TRUE) # could use median 
#mapLat <- mean(filedata$Latitude, na.rm = TRUE) # (but I think mean might center it better)

mapLon <- median(filedata$Longitude, na.rm = TRUE) # could use mean 
mapLat <- median(filedata$Latitude, na.rm = TRUE) # (I think mean might center it better)

# What is "MaxZoom" in the following code?
#   z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
# I coundn't find that function, but it would be useful to automatically set
# the zoom parameter in get_googlemap.

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 13, maptype = 'hybrid')

#plotTitle <- revgeocode(c(mapLon, mapLat)) # using the location as the plot title
# This stopped working for some strange reason - why??? 

filename <- gsub(".csv", "", filename) # remove ".csv" from file name
plotTitle <- filename
plotTitle

p <- ggmap(map) + 
  geom_point(data = filedata, aes(x = Longitude, y = Latitude, color = Combine), size = I(1/2)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude")

# save the .png file
png(paste(filename, ".png", sep = ""), width = 1024, height = 768)
print(p)
makeFootnote(footnote)
dev.off()

# now automate by looping through all of the files in a directory

for(i in 1:length(filelist)) { # look into replacing "for" with "lapply"
  
  filename <- filelist[i]
  # read the variable names on line 3
  varName <- read.csv(filename, header = FALSE, skip = 2, nrows = 1, as.is = TRUE)
  # read the variable units on line 5
  varUnit <- read.csv(filename, header = FALSE, skip = 4, nrows = 1, as.is = TRUE)
  # read in the data starting on line 31
  filedata <- read.csv(filename, header = FALSE, skip = 30, as.is = TRUE)
  varName[1] <- "Index"
  varName[2] <- "Counter" # just made that up
  names(filedata) <- varName
  
  filedata <- within(filedata, {
    Longitude <- GPSLongitude_SF
    Latitude <- GPSLatitude_SF
    Combine <- substr(filename, 13, 13)
  })
  
  mapLon <- median(filedata$Longitude, na.rm = TRUE)
  mapLat <- median(filedata$Latitude, na.rm = TRUE)
  map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 13, maptype = 'hybrid')
  
  #plotTitle <- revgeocode(c(mapLon, mapLat)) # using the location as the plot title
  
  filename <- gsub(".csv", "", filename) # remove ".csv" from file name
  plotTitle <- filename
    
  p <- ggmap(map) + 
    geom_point(data = filedata, aes(x = Longitude, y = Latitude, color = Combine), size = I(1/2)) +
    labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
  
  # save the .png file

  png(paste(filename, ".png", sep = ""), width = 1024, height = 768)
  print(p)
  makeFootnote(footnote)
  dev.off()
}