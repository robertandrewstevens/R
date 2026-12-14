







summary(lm(DryYield ~ YieldWet, data = copbrTest2), cor = FALSE)

par(pty = "s")
with(copbrTest2, plot(65.657 + 15.7339*YieldWet, DryYield, pch = 20, col = "red"))
abline(0, 1)


head(copbrTest2$Time)
library(lubridate)
copbrTest2$DateTime <- mdy_hms(copbrTest2$Time)
head(copbrTest2$DateTime)





dim(copbrTest)
copbrTest2 <- copbrTest[copbrTest$DryYield2 >= 0.6, ] # remove 0 values per SB's suggestion - use threshold, like 0.6? (like plot)
dim(copbrTest2)
summary(copbrTest2$DryYield2)
min(copbrTest2$DryYield2)

copbrTest2 <- copbrTest2[copbrTest2$DryYield2 <= 13, ] # remove values > 13 per SB's suggestion
dim(copbrTest2)
summary(copbrTest2$DryYield2)




plotTitle <- "Combine Path Color Coded by 2630 Dry Yield (t/ha)"
ggmap(map) + 
  geom_point(data = copbrTest2, aes(x = POINT_X, y = POINT_Y, color = DryYield2), size = I(4/10),
             alpha = I(1/2)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10))
makeFootnote(footnote)

copbrTest3 <- copbrTest[copbrTest$w_t_h_c != 0, ] # remove 0 values per SB's suggestion
dim(copbrTest3)
summary(copbrTest3$w_t_h_c)

plotTitle <- "Combine Path Color Coded by LDE Yield (t/ha)"
ggmap(map) + 
  geom_point(data = copbrTest3, aes(x = POINT_X, y = POINT_Y, color = w_t_h_c), size = I(4),
             alpha = I(1/2)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10))
makeFootnote(footnote)

# pull in the WDS data (like MGDL data)

wdsData <- read.csv("Mappe1.csv", header = TRUE, as.is = TRUE)
str(wdsData)

mapLon <- median(compareData$vtCOPBRLongitude, na.rm = TRUE)
mapLat <- median(compareData$vtCOPBRLattitude, na.rm = TRUE)

c(mapLon, mapLat)

# The location is:
#revgeocode(c(mapLon, mapLat))

qplot(vtCOPBRLongitude, vtCOPBRLattitude, data = wdsData) +
  coord_map()

plotTitle <- "WDS Data Paths by Field Test"
map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 16, maptype = 'hybrid')

ggmap(map) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

ggmap(map) + 
  geom_path(data = wdsData, aes(x = vtCOPBRLongitude, y = vtCOPBRLattitude), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude")
makeFootnote(footnote)

dim(wdsData)
wdsData2 <- wdsData[wdsData$vtCOPBRYield != 0, ] # remove 0 values per SB's suggestion
dim(wdsData2)

wdsData2 <- wdsData2[wdsData2$vtCOPBRYield <= 13, ] # remove values > 13 per SB's suggestion
dim(wdsData2)

wdsData2 <- wdsData2[!is.na(wdsData2$vtCOPBRYield), ] # remove missing values - clutter up the plots
dim(wdsData2)

summary(wdsData2$vtCOPBRYield)

plotTitle <- "Combine Path Color Coded by WDS Yield (t/ha)"
ggmap(map) + 
  geom_point(data = wdsData2, aes(x = vtCOPBRLongitude, y = vtCOPBRLattitude, color = vtCOPBRYield), size = I(2)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10))
makeFootnote(footnote)

plotTitle <- "Combine Path Color Coded by WDS Yield (t/ha)"
ggmap(map) + 
  geom_point(data = wdsData2, aes(x = vtCOPBRLongitude, y = vtCOPBRLattitude, color = vtCOPBRYield), size = I(4), 
             alpha = I(1/2)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(10))
makeFootnote(footnote)

# merge the 3 sources, plot side-by-side and color code by Yield

D2630 <- copbrTest2[, c("POINT_X", "POINT_Y", "DryYield2")]
D2630$Source <- rep("2630", dim(D2630)[1])
names(D2630)
names(D2630) <- c("Longitude", "Latitude", "Yield", "Source")

LDE <- copbrTest3[, c("POINT_X", "POINT_Y", "w_t_h_c")]
LDE$Source <- rep("LDE", dim(LDE)[1])
names(LDE)
names(LDE) <- c("Longitude", "Latitude", "Yield", "Source")

WDS <- wdsData2[, c("vtCOPBRLongitude", "vtCOPBRLattitude", "vtCOPBRYield")]
WDS$Source <- rep("WDS", dim(WDS)[1])
names(WDS)
names(WDS) <- c("Longitude", "Latitude", "Yield", "Source")

mergedData <- rbind(D2630, LDE, WDS)

mapLon <- median(mergedData$Longitude, na.rm = TRUE)
mapLat <- median(mergedData$Latitude, na.rm = TRUE)

c(mapLon, mapLat)

# The location is:
revgeocode(c(mapLon, mapLat))

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 16, maptype = 'hybrid')

plotTitle <- "Combine Path"
ggmap(map) + 
  geom_point(data = mergedData, aes(x = Longitude, y = Latitude), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source)
makeFootnote(footnote)

plotTitle <- "Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = mergedData, aes(x = Longitude, y = Latitude, color = Yield), size = I(3/4)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source) +
  scale_colour_gradientn(colours = matlab.like(10), limits = c(0.6, 13.0))
makeFootnote(footnote)
ggsave(file="Yield3ways.tiff")

plotTitle <- "Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = mergedData, aes(x = Longitude, y = Latitude, color = Yield), size = I(4/10)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  facet_grid(. ~ Source) +
  scale_colour_gradientn(colours = matlab.like(10), limits = c(0.6, 13.0), 
                         guide = guide_colorbar(barwidth = 1, barheight = 17.5))
makeFootnote(footnote)
ggsave(file="Yield3ways.tiff")

summary(mergedData$Yield[mergedData$Source == "2630"])
summary(mergedData$Yield[mergedData$Source == "LDE"])
summary(mergedData$Yield[mergedData$Source == "WDS"])

library(lattice)
xyplot(Latitude ~ Longitude | Source, data = mergedData, group = round(mergedData$Yield), pch = 15)


write.csv(mergedData, "mergedData.csv")
