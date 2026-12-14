# LdeV1.8.R
# Robert A. Stevens
# 07/24/15
# Purpose:  Plot LDE yield values.

# ToDo:
 
library(ggplot2)     # Used for several of the plots
library(maps)        # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr)        # Used for sorting dataframe to make sure in the correct order
library(ggmap)       # Used for Google Earth style plots
library(colorRamps)  # for matlab.like(...)

setwd("~/COPBR_Test/WdsLde/")
list.files(pattern = "*.csv")

(fileName <- "GMIL15_WHEAT2019_yield.csv")
(plotFile <- gsub(".csv", "", fileName))

# basic information at the beginning of each script
sourceText <- fileName
scriptName <- "LdeV1.8.R"
author <- "RAStevens"
footnote <- paste(sourceText, scriptName, format(Sys.time(), "%d %b %Y"), author, sep=" / ")

# default footnote is today's date, cex = 0.5 (size) and color is a kind of grey

makeFootnote <- function(footnoteText = format(Sys.time(), "%d %b %Y"), size = 0.5, color = grey(0.5)) {
  require(grid)
  pushViewport(viewport())
  grid.text(label= footnoteText ,
            x = unit(1,"npc") - unit(2, "mm"),
            y = unit(2, "mm"),
            just = c("right", "bottom"),
            gp = gpar(cex = size, col = color))
  popViewport()
}

copbrTest <- read.csv(fileName, header = TRUE, as.is = TRUE)
str(copbrTest)

#names(copbrTest) <- c("FID", "ID", "GRIDCODE", "Yield", "ORIG_FID", "Longitude", "Latitude")
# OBJECTID  Id	gridcode	ORIG_FID	Yield	POINT_X	POINT_Y
names(copbrTest) <- c("OBJECTID", "Id", "gridcode", "ORIG_FID", "Yield", "Longitude", "Latitude")
str(copbrTest)

plotTitle <- paste("Combine Path")
plotTitle
qplot(Longitude, Latitude, data = copbrTest) +
  coord_map() +
  labs(title = plotTitle, x = "Longitude", y = "Latitude")
makeFootnote(footnote)

summary(copbrTest$Yield)
sd(copbrTest$Yield, na.rm = TRUE)

#copbrTest$Yield[copbrTest$Yield == -9999] <- NA 
copbrTest$Yield[round(copbrTest$Yield) == -7499] <- NA 
summary(copbrTest$Yield)
sd(copbrTest$Yield, na.rm = TRUE)

plotTitle <- "Yield density plot"
ggplot(copbrTest, aes(x = Yield)) + 
  geom_density(size = I(1), adjust = I(1/2)) + # play with "size" and "adjust" to avoid overlap
  geom_hline(yintercept = 0, color = "grey", size = I(1)) + 
  labs(title = plotTitle, x = "Yield (bu/ac)") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))

# Using midpoint to center plot
mapLon <- with(copbrTest, (min(Longitude, na.rm = TRUE) + max(Longitude, na.rm = TRUE))/2)
mapLat <- with(copbrTest, (min(Latitude , na.rm = TRUE) + max(Latitude , na.rm = TRUE))/2)

c(mapLon, mapLat)

#The location is:
(location <- revgeocode(c(mapLon, mapLat)))
# gmil15_barleyn_results.csv @ "Wolfshofer Weg 68, 17349 Lindetal, Germany"
# gmil15_barleys_results.csv @ "Wolfshofer Weg 50A, 17349 Lindetal, Germany"
# gmil15_canola_results.csv @ "Wolfshofer Weg 68, 17349 Lindetal, Germany"
# GMIL15_CANOLA_YIELD2004.csv @ "MST46, 17094 Cölpin, Germany"
# GMIL15_CANOLA_YIELD2005.csv @ "Wolfshofer Weg 61, 17349 Lindetal, Germany"
# GMIL15_CANOLA_YIELD2013.csv @ "Wolfshofer Weg 68, 17349 Lindetal, Germany"
# GMIL15_CANOLA_YIELD2018.csv @ "Wolfshofer Weg 68, 17349 Lindetal, Germany"
# GMIL15_WHEAT2006_yield.csv @ "Wolfshofer Weg 59, 17349 Lindetal, Germany"
# GMIL15_WHEAT2009_yield.csv @ "B104, 17349 Lindetal, Germany"
# GMIL15_WHEAT2019_yield.csv @ "Wolfshofer Weg 68, 17349 Lindetal, Germany"

qplot(Longitude, Latitude, data = copbrTest) +
  coord_map()

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 15, maptype = 'hybrid')

plotTitle <- "Data Paths"
ggmap(map) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

min(copbrTest$Longitude)
max(copbrTest$Longitude)
min(copbrTest$Latitude)
max(copbrTest$Latitude)

plotTitle <- location
ggmap(map) + 
  geom_point(data = copbrTest, aes(x = Longitude, y = Latitude), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(13.5025, 13.5225)) +
  scale_y_continuous(limits = c(53.4980, 53.5030)) 
makeFootnote(footnote)

summary(copbrTest$Yield)

plotTitle <- paste(location, "\n", plotFile)
ggmap(map) + 
  scale_shape_identity() +
  geom_point(data = copbrTest, aes(x = Longitude, y = Latitude, color = Yield, shape = 15), 
             size = I(5)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(13.5025, 13.5225)) +
  scale_y_continuous(limits = c(53.4980, 53.5030)) 
makeFootnote(footnote)
ggsave(file = paste0(plotFile, "_.tiff"))

#scale_colour_gradientn(colours = matlab.like(64), limits = c(0.6, 20.0), 
#                       guide = guide_colorbar(barwidth = 1, barheight = 20)) +

