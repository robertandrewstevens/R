# drape.plot-HAV3.0.R
# Robert A. Stevens
# 10/22/15
# Purpose:  Prototype 3D plots for Hadoop implementation
# Source:   http://www.image.ucar.edu/~nychka/Fields/Help/drape.plot.html

library(fields)     # for 'drape.plot' and 'tim.color'
library(akima)      # for 'interp'
library(Imap)       # for 'gdist'
library(tgp)        # for 'interp.loess'
library(ggplot2)
library(maps)
library(ggmap)
library(colorRamps)
library(grid)
library(doBy)


# define constants
gridSize <- 12.9  # to match HWI
useSpan  <- 0.5   # Span value used for interp.loess
zFactor  <- 2     # Z-axis (altitude) scale factor to intentionally exaggerate terrain
numColor <- 64    # Number of Colors for 'tim.color' (to look like a MATLAB plot)
isoTheta <- 30    # show isometric view with theta = 30
isoPhi   <- 30    # show isometric view with phi = 30

setwd("~/")
HA  <- read.csv("stocksField5A.csv", header = TRUE, as.is = TRUE) # extracted from Hadoop
HA2 <- subset(HA, !is.na(pro)) # for smoothing pro - no missing values allowed

table(HA$hwi) # all 12.19
table(HA$hwu) # 1.52, 3.05, 4.57, 6.10, 7.62, 9.14, 10.67, 12.19

# scaling lon, lat to set number of columns/rows to get specified grid
# and z-axis (altitude, meters) to look proportional

minX <- with(HA, min(lon, na.rm = TRUE))
maxX <- with(HA, max(lon, na.rm = TRUE))
minY <- with(HA, min(lat, na.rm = TRUE))
maxY <- with(HA, max(lat, na.rm = TRUE))
minZ <- with(HA, min(a, na.rm = TRUE))
maxZ <- with(HA, max(a, na.rm = TRUE))

xdist1 <- gdist(minX, minY, maxX, minY, units = "m") 
xdist2 <- gdist(minX, maxY, maxX, maxY, units = "m") 
xdist  <- max(xdist1, xdist2)
xinc   <- round(xdist/gridSize) # number of X-axis increments for grid

ydist1 <- gdist(minX, minY, minX, maxY, units = "m") 
ydist2 <- gdist(maxX, minY, maxX, maxY, units = "m") 
ydist  <- max(ydist1, ydist2)
yinc   <- round(ydist/gridSize) # number of Y-axis increments for grid

zdist  <- (maxZ - minZ)
zScale <- max(zdist/xdist, zdist/ydist) # use min instead?

# Dohn (10/19/15):
# "I like the altitude scaling.  However, I do not like the smoothing.  
# The smoothing removes the interesting transient insights from the results.  
# I would prefer much less or no smoothing."

# make altitude smoother (but not variable used for color - 'pro' in this case)
im1 <- with(HA, interp.loess(lon, lat, a, gridlen = c(xinc, yinc), span = useSpan))
im2 <- with(HA2, interp(lon, lat, pro, duplicate = "user", dupfun = "max", nx = xinc, ny = yinc))

# Make a table of occurences of lon/lat on a grid and identify cells with 0 values
# using 'cut' with x and y sequence with 'table'
xyTable <- table(cut(HA$lon, breaks = c(im1$x, Inf)), cut(HA$lat, breaks = c(im1$y, Inf)))

# use cell counts = 0 as criterion to remove sections inside the convex hull with no data
# That is, make "im1" and "im2" NA after interpolation
im1$z[xyTable == 0] <- NA
im2$z[xyTable == 0] <- NA

M <- nrow(im1$z)
N <- ncol(im1$z)
x <- seq(0, 1, , M)
y <- seq(0, 1, , N)

# remove default wireframe box:  "box = FALSE"

drape.plot(x, y, im1$z, im2$z, col = tim.colors(numColor), theta = isoTheta, phi = isoPhi, 
           horizontal = FALSE, scale = FALSE, expand = zFactor*zScale,
           xlab = "Longitude", ylab = "Latitude", zlab = "Altitude", box = FALSE)

mapLon <- with(HA, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
mapLat <- with(HA, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)

cat("The location is:\n")
(revgeocode(c(mapLon, mapLat)))
# "Pebble Rd, Sharon Springs, KS 67758, USA"

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid')

minX <- with(HA, min(lon, na.rm = TRUE))
minX <- round(minX, 4)

maxX <- with(HA, max(lon, na.rm = TRUE))
maxX <- round(maxX, 4)

minY <- with(HA, min(lat, na.rm = TRUE))
minY <- round(minY, 4)

maxY <- with(HA, max(lat, na.rm = TRUE))
maxY <- round(maxY, 4)

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_path(data = HA, aes(x = lon, y = lat, color = pro), size = I(4)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = pro), size = I(4), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h) and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 
ggsave("StocksField5A-pro.tiff")

names(HA)
table(HA$serialnumber)

HA$combine[HA$serialnumber == '1H0S680STD0765216'] <- '1'
HA$combine[HA$serialnumber == '1H0S680SPD0765217'] <- '2'
HA$combine[HA$serialnumber == '1H0S690SVET765312'] <- '3'
HA$combine[HA$serialnumber == '1H0S690SLET765314'] <- '4'

table(HA$combine)
max(table(HA$combine))

plotTitle <- "Stocks Field 5A Color Coded by Combine and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 
ggsave("StocksField5A-combine.tiff")

plotTitle <- "Stocks Field 5A Combine Points Shaded by Counts and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat), 
             size = I(2), alpha = I(1/111), color = "red") +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 



###### how number of points at each lon/lat combination - 111?  Need to prove this is an issue



# point size = 4 has some gaps between row, point size = 5 does not
# need to only plot 1st point at same lon/lat - remove 2nd, 3rd, 4th... - easy way?





maxPro <- summaryBy(pro ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                    FUN = max, na.rm = TRUE)

cellCount <- summaryBy(pro ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                    FUN = length)

maxYield <- summaryBy(yield ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                      FUN = max, na.rm = TRUE)

meanCb <- summaryBy(cb ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                   FUN = mean, na.rm = TRUE)

maxHwu <- summaryBy(hwu ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                    FUN = max, na.rm = TRUE) # use something besides max? 
minHwu <- summaryBy(hwu ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                    FUN = min, na.rm = TRUE) # use something besides max? 
# Need value that corresponds to  max pro value - which function with pro, lon, lat???



table(HA$combine)
max(with(subset(HA, ms %in% c(4, 5)), table(lon, lat)))

maxCombine <- summaryBy(combine ~ lon + lat, data = subset(HA, ms %in% c(4, 5)), 
                        FUN = FUN = function(x) {sum(x == 1, na.rm = TRUE)/sph}, na.rm = TRUE)

str(HA) # 44746 values
str(maxPro) # 36852, 36852/44748 = 0.823 = 82.3% unique and 17.6% duplicate
str(maxYield)
str(meanCb)
str(maxHwu)
str(minHwu)

str(cellCount)
max(cellCount$pro.length) # 111

Counts <- table(cellCount$pro.length)
cbind(Counts)
rbind(Counts)

qplot(pro.length, data = cellCount, geom = "histogram", binwidth = 1) +
  labs(title = "Count of (Longitude, Latitude) Pairs", x = "Occurances")  
qplot(pro.length, data = subset(cellCount, pro.length > 1), geom = "histogram", binwidth = 1) +
  labs(title = "Count of (Longitude, Latitude) Pairs - Removing Unique Pairs", x = "Occurances")
qplot(pro.length, data = subset(cellCount, pro.length > 2), geom = "histogram", binwidth = 1) +
  labs(title = "Count of (Longitude, Latitude) Pairs - Removing Unique Pairs and Single Repeats", x = "Occurances")

plotTitle <- "Stocks Field 5A Color Coded by Cell Counts"
ggmap(map) + 
  geom_point(data = cellCount, aes(x = lon, y = lat, color = pro.length), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 35)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Stocks Field 5A, Point Sized Based on Cell Counts and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = cellCount, aes(x = lon, y = lat, size = sqrt(pro.length))) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 
ggsave("StocksField5A-counts.tiff")

plotTitle <- "Stocks Field 5A, Point Sized Based on Cell Counts and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = cellCount, aes(x = lon, y = lat, size = pro.length)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 
ggsave("StocksField5A-counts1.tiff")


plotTitle <- "Stocks Field 5A, Point Sized Based on Cell Counts, Excluding Unique and in MS = 4 or 5"
ggmap(map) + 
  geom_point(data = subset(cellCount, pro.length > 1), aes(x = lon, y = lat, size = pro.length)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 
ggsave("StocksField5A-counts2.tiff")


maxPro$yield <- maxYield$yield.max
maxPro$cb <- meanCb$cb.mean
maxPro$hwuMax <- maxHwu$hwu.max
maxPro$hwuMin <- minHwu$hwu.min

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = maxPro, aes(x = lon, y = lat, color = pro.max), size = I(1), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_point(data = maxPro, aes(x = lon, y = lat, color = yield), size = I(5), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 


plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = maxPro, aes(x = lon, y = lat, color = pro.max), size = I(1), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

# seems headland turns are still included in MS 4 and 5 - confirm

with(HA, table(ms, pro == 0))
# MS = 4, 125 of 1053 are 0, ~12%
# MS = 5, 2572 of 34575 are 0, ~7%

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max), 
             size = I(5), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max), 
             size = I(5), shape = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max), 
             size = I(7), shape = '-') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max), 
             size = I(5), shape = '\\') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

# need to merge in cb (compass bearing)

str(maxPro)

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_text(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max, angle = cb), 
             size = I(5), label = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_point(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = cb), 
            size = I(5), shape = 15) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_text(data = subset(maxPro, pro.max > 0), aes(x = lon, y = lat, color = pro.max, angle = (cb - 90)), 
            size = I(7), label = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

# add in effect of HWU (vs. HWI) - need to add that to data frame

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_text(data = subset(maxPro, pro.max > 0), 
            aes(x = lon, y = lat, color = pro.max, angle = (cb - 90), size = hwuMax), 
            label = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Productivity (t/h)"
ggmap(map) + 
  geom_text(data = subset(maxPro, pro.max > 0), 
            aes(x = lon, y = lat, color = pro.max, angle = (cb - 90), size = hwuMin), 
            label = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Stocks Field 5A Combine Path Color Coded by Yield (t/ha)"
ggmap(map) + 
  geom_text(data = subset(maxPro, pro.max > 0), 
            aes(x = lon, y = lat, color = yield, angle = (cb - 90), size = hwuMin), 
            label = '|') +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

#plotTitle <- "Stocks Field 5A Combine Path Color Coded by Yield (t/ha)"
#ggmap(map) + 
#  geom_text(data = subset(maxPro, pro.max > 0), 
#            aes(x = lon, y = lat, color = yield, angle = (cb - 90), size = hwuMin), 
#            label = '|') +
#  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
#  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 5),
#                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
#  scale_x_continuous(limits = c(minX, maxX)) +
#  scale_y_continuous(limits = c(minY, maxY)) +
#  facet_wrap(~Combine) # if can add this to new DF


# Lat/Lon decimal places
Lon <- nchar(gsub("(.*\\.)|([0]*$)", "", as.character(HA$lon))) 
Lat <- nchar(gsub("(.*\\.)|([0]*$)", "", as.character(HA$lat))) 

decimals <- data.frame(Longitude = Lon, Latitude = Lat)

qplot(Longitude, data = decimals, geom = "histogram", binwidth = 1) +
  labs(title = "Count of Longitude Decimal Places", x = "Decimal Places") +
  theme(axis.text=element_text(size=14),
        axis.title=element_text(size=18,face="bold"))

qplot(Latitude, data = decimals, geom = "histogram", binwidth = 1) +
  labs(title = "Count of Latitude Decimal Places", x = "Decimal Places")

table(Lon)
table(Lat)

100*round(table(Lon)/sum(table(Lon)), 3)
100*round(table(Lat)/sum(table(Lat)), 3)

table(Lon, Lat)

100*round(table(Lon, Lat)/sum(table(Lon, Lat)), 3)

Lon <- sort(unique(Lon))
Lat <- sort(unique(Lat))
cat("Longitude has", Lon, "decimal places")
cat("Latitude  has", Lat, "decimal places")
