# WdsLdeV1.0.R
# Robert A. Stevens
# 07/09/15
# Purpose:  Visually compare WDS and LDE yield values.

# From: Seusy Michael C 
# Sent: Thursday, July 09, 2015 11:10 AM
# To: Stevens Robert A
# Subject: icfl14_wheat_med_results.7z

# Attached is the first fields data. I am having to do the work by hand so it is taking longer than I expected but I will try and finish all of the fields today. Your key to the columns is below:
  
# Column   Meaning
# FID	     Ignore
# FID_1	   Ignore
# Field1	 Latitude
# Field2	 Longitude
# Field3	 Yield from Sebastian
# FID_2	   Ignore
# ID	     Ignore
# GRIDCODE Ignore
# Yield	   Yield from estimate

# Please have a look at this as soon as you can and let me know if it is not what you need. 
# I will keep producing these tables as if they are what you need. 
# Once I hear from you I will upload what I have finished to the FTP site.

library(ggplot2)     # Used for several of the plots
library(maps)        # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr)        # Used for sorting dataframe to make sure in the correct order
library(ggmap)       # Used for Google Earth style plots
library(colorRamps)  # for matlab.like(...)

# basic information at the beginning of each script
sourceText <- "icfl14_wheat_med_results"
scriptName <- "WdsLdeV1.0.R"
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

setwd("~/COPBR_Test/WdsLde/")

list.files(pattern = "*.csv")

copbrTest <- read.csv("icfl14_wheat_med_results.csv", header = TRUE, as.is = TRUE)
str(copbrTest)

names(copbrTest) <- c("FID", "FID_1", "Latitude", "Longitude", "YieldWDS", "FID_2", "ID", "GRIDCODE", "YieldLDE")
str(copbrTest)

plotTitle <- paste("Combine Path")
plotTitle
qplot(Longitude, Latitude, data = copbrTest) +
  coord_map() +
  labs(title = plotTitle, x = "Longitude", y = "Latitude")
makeFootnote(footnote)

summary(copbrTest$YieldWDS)
sd(copbrTest$YieldWDS, na.rm = TRUE)

plotTitle <- "WDS Yield density plot"
ggplot(copbrTest, aes(x = YieldWDS)) + 
  geom_density(size = I(1), adjust = I(1/2)) + # play with "size" and "adjust" to avoid overlap
  geom_hline(yintercept = 0, color = "grey", size = I(1)) + 
  labs(title = plotTitle, x = "DryYield (bu/ac)") +
  scale_x_continuous(expand = c(0, 0), lim = c(0, 25)) +
  scale_y_continuous(expand = c(0, 0))

summary(copbrTest$YieldLDE)
copbrTest$YieldLDE <- with(copbrTest, ifelse(YieldLDE == -9999, NA, YieldLDE))
summary(copbrTest$YieldLDE)
sd(copbrTest$YieldLDE, na.rm = TRUE)

plotTitle <- "LDE Yield density plot"
ggplot(copbrTest, aes(x = YieldLDE)) + 
  geom_density(size = I(1), adjust = I(1/2)) + # play with "size" and "adjust" to avoid overlap
  geom_hline(yintercept = 0, color = "grey", size = I(1)) + 
  labs(title = plotTitle, x = "DryYield (bu/ac)") +
  scale_x_continuous(expand = c(0, 0), lim = c(0, 25)) +
  scale_y_continuous(expand = c(0, 0))

# Try using midpoint to center plot better

mapLon <- with(copbrTest, (min(Longitude, na.rm = TRUE) + max(Longitude, na.rm = TRUE))/2)
mapLat <- with(copbrTest, (min(Latitude , na.rm = TRUE) + max(Latitude , na.rm = TRUE))/2)

c(mapLon, mapLat)

#The location is:
revgeocode(c(mapLon, mapLat))
# icfl14_wheat_med_results @ "Gutshof, 17219 Groß Flotow, Germany"

qplot(Longitude, Latitude, data = copbrTest) +
  coord_map()

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid')

plotTitle <- "Data Paths"
ggmap(map) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

plotTitle <- "Data Paths"
ggmap(map) + 
  geom_point(data = copbrTest, aes(x = Longitude, y = Latitude), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

ggplot(copbrTest, aes(x = YieldWDS)) + 
  geom_density(size = I(1), adjust = I(1/2)) + 
  labs(title = "WDS Yield density plot", x = "Yield (t/ha)") +
  geom_hline(yintercept=0, color = "grey", size = I(1)) + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 25)) +
  scale_y_continuous(expand = c(0, 0))

ggplot(copbrTest, aes(x = YieldLDE)) + 
  geom_density(size = I(1), adjust = I(1/2)) + 
  labs(title = "LDE Predicted Yield density plot", x = "Yield (t/ha)") +
  geom_hline(yintercept=0, color = "grey", size = I(1)) + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 25)) +
  scale_y_continuous(expand = c(0, 0))

# "stack" the 2 sources, plot side-by-side and color code by Yield

WDS <- copbrTest[, c("Longitude", "Latitude", "YieldWDS")]
WDS$Source <- rep("WDS", dim(WDS)[1])
names(WDS)
names(WDS) <- c("Longitude", "Latitude", "Yield", "Source")

LDE <- copbrTest[, c("Longitude", "Latitude", "YieldLDE")]
LDE$Source <- rep("LDE", dim(LDE)[1])
names(LDE)
names(LDE) <- c("Longitude", "Latitude", "Yield", "Source")

mergedData <- rbind(WDS, LDE)

plotTitle <- "Combine Path"
ggmap(map) + 
  geom_point(data = mergedData, aes(x = Longitude, y = Latitude), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source)
makeFootnote(footnote)

plotTitle <- "Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = mergedData, aes(x = Longitude, y = Latitude, color = Yield), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source) +
  scale_colour_gradientn(colours = matlab.like(10), limits = c(0.6, 13.0), 
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(12.99, 13.025)) +
  scale_y_continuous(limits = c(53.5525, 53.565)) 
makeFootnote(footnote)
#ggsave(file="Yield2ways.tiff")

ggplot(mergedData, aes(x = Yield, color = Source)) + 
  geom_density(size = I(3/2), adjust = I(1/2)) + 
  labs(title = "Yield density plot", x = "Yield (t/ha)") +
  geom_hline(yintercept=0, color = "grey", size = I(1)) + 
  scale_x_continuous(expand = c(0, 0), limits = c(0.6, 13.0)) +
  scale_y_continuous(expand = c(0, 0)) 
makeFootnote(footnote)

summary(mergedData$Yield[mergedData$Source == "LDE"])
summary(mergedData$Yield[mergedData$Source == "WDS"])

#write.csv(mergedData, "mergedData.csv")

# remove zero, esp. WDS

dim(mergedData)
mergedData2 <- mergedData[mergedData$Yield != 0, ] # remove 0 values per SB's suggestion
dim(mergedData2)

mergedData2 <- mergedData2[mergedData2$Yield <= 13, ] # remove values > 13 per SB's suggestion
dim(mergedData2)

mergedData2 <- mergedData2[!is.na(mergedData2$Yield), ] # remove missing values - clutter up the plots
dim(mergedData2)

ggplot(mergedData2, aes(x = Yield, color = Source)) + 
  geom_density(size = I(3/2), adjust = I(1/2)) + 
  labs(title = "Yield density plot", x = "Yield (t/ha)") +
  geom_hline(yintercept=0, color = "grey", size = I(1)) + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 15)) +
  scale_y_continuous(expand = c(0, 0)) 
makeFootnote(footnote)
#ggsave(file = "X82E-923Yield3Density.tiff")

summary(mergedData2$Yield[mergedData2$Source == "LDE"])
summary(mergedData2$Yield[mergedData2$Source == "WDS"])

sd(mergedData2$Yield[mergedData2$Source == "LDE"])
sd(mergedData2$Yield[mergedData2$Source == "WDS"])


plotTitle <- "Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = mergedData2, aes(x = Longitude, y = Latitude, color = Yield), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source) +
  scale_colour_gradientn(colours = matlab.like(10), limits = c(0.6, 13.0), 
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
makeFootnote(footnote)
#ggsave(file = "X82E-923Yield3Map.tiff")

# 1. Add the statistical averages and standard deviations to the distribution comparison plot 
#    to then have clarity on the numerical differences. 

summary(mergedData2$Yield[mergedData2$Source == "LDE"])
summary(mergedData2$Yield[mergedData2$Source == "WDS"])

sd(mergedData2$Yield[mergedData2$Source == "LDE"])
sd(mergedData2$Yield[mergedData2$Source == "WDS"])

# 2. Calculate a spatial difference map between the LDE and WDS 
#    Map differences between LDE & 2630 and LDE & WDS - "difference" plot (residuals)

copbrTest$YieldDiff <- with(copbrTest, YieldLDE - YieldWDS)

plotTitle <- "LDE Predicted Yield (t/ha) - WDS Yield (t/ha)"
ggmap(map) + 
  geom_point(data = copbrTest, aes(x = Longitude, y = Latitude, color = YieldDiff), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10), guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(12.99, 13.025)) +
  scale_y_continuous(limits = c(53.5525, 53.565)) 
makeFootnote(footnote)
#ggsave(file = "X82E-923YieldDiffA.tiff")


# remove Yield = 0 and Yield > 13 to see if it makes a difference

dim(copbrTest)
copbrTestsub <- copbrTest[copbrTest$YieldWDS != 0, ] # remove 0 values per SB's suggestion
copbrTestsub <- copbrTestsub[copbrTestsub$YieldWDS <= 13, ] # remove values > 13 per SB's suggestion
copbrTestsub <- copbrTestsub[!is.na(copbrTestsub$YieldWDS), ] # remove missing values - clutter up the plots
dim(copbrTestsub)

copbrTestsub$YieldDiff <- with(copbrTestsub, YieldLDE - vtCOPBRYield)

plotTitle <- "LDE Predicted Yield (t/ha) - WDS Yield (t/ha)"
ggmap(map) + 
  geom_point(data = copbrTestsub, aes(x = Longitude, y = Latitude, color = YieldDiff), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10), guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(12.99, 13.025)) +
  scale_y_continuous(limits = c(53.5525, 53.565)) 
makeFootnote(footnote)
#ggsave(file = "X82E-923YieldDiffAsub.tiff")


# 3. Subtract difference in Median(LDE) & Median(WDS) from LDE value 
#    and see if distributions align on density plot -> offset/bias in LDE prediction
#    Map adjusted LDE values (subtract offset/bias)

bias <- median(mergedData2$Yield[mergedData2$Source == "LDE"]) - 
        median(mergedData2$Yield[mergedData2$Source == "WDS"])
bias

mergedData3 <- mergedData2
mergedData3$Yield[mergedData3$Source == "LDE"] <- mergedData3$Yield[mergedData3$Source == "LDE"] - bias

ggplot(mergedData3, aes(x = Yield, color = Source)) + 
  geom_density(size = I(3/2), adjust = I(1/2)) + 
  labs(title = "Yield density plot", x = "Yield (t/ha)") +
  geom_hline(yintercept=0, color = "grey", size = I(1)) + 
  scale_x_continuous(expand = c(0, 0), limits = c(0, 15)) +
  scale_y_continuous(expand = c(0, 0)) 
makeFootnote(footnote)
#ggsave(file = "X82E-923Yield3DensityB.tiff")

plotTitle <- "Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = mergedData3, aes(x = Longitude, y = Latitude, color = Yield), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source) +
  scale_colour_gradientn(colours = matlab.like(10), limits = c(0.6, 13.0), 
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(12.99, 13.025)) +
  scale_y_continuous(limits = c(53.5525, 53.565)) 
makeFootnote(footnote)
#ggsave(file = "X82E-923Yield3MapAdj2.tiff")

bias
copbrTest$YieldDiff2 <- with(copbrTest, YieldLDE - bias - YieldWDS)

plotTitle <- "LDE Predicted Yield (t/ha) - WDS Yield (t/ha)"
ggmap(map) + 
  geom_point(data = copbrTest, aes(x = Longitude, y = Latitude, color = YieldDiff2), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10), guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(12.99, 13.025)) +
  scale_y_continuous(limits = c(53.5525, 53.565)) 
makeFootnote(footnote)
