# StocksV2.0.R
# Robert A. Stevens
# 04/07/16
# Purpose:  Try to statistically removed the variation in mf, pro, and yield due to combines (not the field)

# To Do:
# 1. 


# load libraries/packages
library(RODBC)
library(ggplot2)    # Called by ggmap
library(ggmap)      # Used for Google Earth style plots
library(colorRamps) # for matlab.like(...)
#library(RColorBrewer)
library(mgcv)       # for 'gam'
library(gridExtra)  # for 'grid.arrange'
library(doBy)

# define functions
#clrs.spec <- colorRampPalette(rev(brewer.pal(11, "Spectral")))
#clrs.hcl <- function(n) {
#  hcl(h = seq(230, 0, length.out = n), 
#      c = 60, l = seq(10, 90, length.out = n), 
#      fixup = TRUE)
#}

# define crop families
Barley   <- c( 2, 43, 44, 45)      
Canola	 <- c( 3, 17, 37, 38)			
Corn	   <- c( 4, 41)					
Soybeans <- c(23)						
Wheat	   <- c(26, 27, 28, 29, 30, 31, 32)
Popcorn  <- c(15, 16, 42) # (yellow, white), mainly S680
Oats     <- c(12, 40) # (Euro, Oats), mainly S680
Sunflow  <- c(24, 25, 34, 35) # (Oil, E Ind, E Oil), mainly S670
EdiBeans <- c( 5,  8, 11, 47) # Lentils/Navy Beans/Lupins, mainly S680

setwd("~/")

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe dhvha01.session_epoch_log", believeNRows = FALSE)
str(availData)
availData$col_name

# R4 S680 combines
# 1H0S680STD0765216	Stocks #1
# 1H0S680SPD0765217	Stocks #2

# R4 S690 combines
# 1H0S690SVET765312 Stocks #3
# 1H0S690SLET765314	Stocks #4

allData <- sqlQuery(conn, 
                    "SELECT *
                     FROM   dhvha01.session_epoch_log
                     WHERE  serialnumber IN ('1H0S680STD0765216', '1H0S680SPD0765217', '1H0S690SVET765312', '1H0S690SLET765314')", 
                    believeNRows = FALSE)

#DFnames <- names(allData)
#DFnames <- gsub("wds_full_processed_output.", "", DFnames)
#names(allData) <- DFnames

str(allData)
cbind(table(allData$field))

Field <- subset(allData, field == "607 W Half of 6 West")

table(as.character(Field$field)) # just to check - 60613 values

#write.csv(stocksField5A, "stocksField5A.csv", row.names = FALSE)

HA <- Field

minX <- with(HA, min(lon, na.rm = TRUE))
minX <- round(minX, 4)

maxX <- with(HA, max(lon, na.rm = TRUE))
maxX <- round(maxX, 4)

minY <- with(HA, min(lat, na.rm = TRUE))
minY <- round(minY, 4)

maxY <- with(HA, max(lat, na.rm = TRUE))
maxY <- round(maxY, 4)

minZ <- with(HA, min(a, na.rm = TRUE))
minZ <- round(minZ, 4)

maxZ <- with(HA, max(a, na.rm = TRUE))
maxZ <- round(maxZ, 4)

#xlim <- c(minX, maxX)
#ylim <- c(minY, maxY)
#zlim <- c(minZ, maxZ)

mapLon <- with(HA, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
mapLat <- with(HA, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)
cbind(mapLon, mapLat)

cat("The location is:\n")
(revgeocode(c(mapLon, mapLat)))
# "18400-18460 293rd Ave, Pierre, SD 57501, USA"
# Fort Pierre, South Dakota is in the Central Time Zone

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid')

# Slide 30:  pro vs. time (need to create DateTime adjusted for time zone - US Central?)
# show all data and then by day (2 days?)


HA$DateTime <-with(HA, .POSIXct(ISOdatetime(gpsy, gpsm, gpsd, gpsh, gpsmi, gpss, tz = "GMT"), tz = "America/Chicago"))
HA$VIN <- as.factor(HA$serialnumber)
HA$Combine <- rep("", length(HA$VIN))
HA$Combine[HA$VIN == '1H0S680STD0765216'] <- 'Stocks #1'
HA$Combine[HA$VIN == '1H0S680SPD0765217'] <- 'Stocks #2'
HA$Combine[HA$VIN == '1H0S690SVET765312'] <- 'Stocks #3'
HA$Combine[HA$VIN == '1H0S690SLET765314'] <- 'Stocks #4'


HA$crop <- rep(NA, length(HA$hmcid))
HA$crop[HA$hmcid %in% Barley  ] <- "Barley"
HA$crop[HA$hmcid %in% Canola  ] <- "Canola"
HA$crop[HA$hmcid %in% Corn    ] <- "Corn"
HA$crop[HA$hmcid %in% Soybeans] <- "Soybeans"
HA$crop[HA$hmcid %in% Wheat   ] <- "Wheat"
HA$crop[HA$hmcid %in% Popcorn ] <- "Popcorn"
HA$crop[HA$hmcid %in% Oats    ] <- "Oats"
HA$crop[HA$hmcid %in% Sunflow ] <- "Sunflow"
HA$crop[HA$hmcid %in% EdiBeans] <- "EdiBeans"

table(as.character(HA$crop)) # just to check - 60613 Wheat values


#if(unique(HA$crop) == "Wheat") proMax <- 60
#else proMax <- 120 # for Corn but not others?

#proMax <- max(HA$pro, na.rm = TRUE)

plotTitle <- "Stocks Field 607 W Half of 6 West"

# Machine States

HA$MS <- as.factor(HA$ms)

p1 <- ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

p2 <- ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

grid.arrange(p1, p2, ncol = 2)

# show combine path:  MS = all and MS = 4 or 5

p1 <- ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle, "Combine Paths"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

p2 <- ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle, "Combine Paths in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

grid.arrange(p1, p2, ncol = 2)


p1 <- ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = gpssp), size = I(1)) +
  labs(title = paste(plotTitle, "GPS Speed in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

HA$HWU <- as.factor(HA$hwu)
p2 <- ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = HWU), size = I(1)) +
  labs(title = paste(plotTitle, "Header Width in Use in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

grid.arrange(p1, p2, ncol = 2)




# mf, yield and pro in MS = all

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = paste(plotTitle, "Mass Flow"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = paste(plotTitle, "Yield"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle, "Productivity"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

# show in MS = 4 or 5

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = paste(plotTitle, "Mass Flow in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = paste(plotTitle, "Yield in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle, "Productivity in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

# show by mf, yield, pro by combine (2 x 2 grid) - MS = all and MS = 4 or 5


ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = paste(plotTitle, "Mass Flow"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = paste(plotTitle, "Yield"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle, "Productivity"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

# show in MS = 4 or 5

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = paste(plotTitle, "Mass Flow in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = paste(plotTitle, "Yield in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle, "Productivity in Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

# show density plots, color coded by combine

ggplot(data = subset(HA, ms %in% c(4, 5)), aes(x = mf, color = Combine)) + 
  geom_density() +
  labs(title = paste(plotTitle, "Mass Flow in Machine States 4 & 5"), x = "Mass Flow") 

ggplot(data = subset(HA, ms %in% c(4, 5)), aes(x = yield, color = Combine)) + 
  geom_density() +
  labs(title = paste(plotTitle, "Yield in Machine States 4 & 5"), x = "Mass Flow") +
  scale_x_continuous(limits = c(0, 7.5)) 

ggplot(data = subset(HA, ms %in% c(4, 5)), aes(x = pro, color = Combine)) + 
  geom_density() +
  labs(title = paste(plotTitle, "Productivity in Machine States 4 & 5"), x = "Mass Flow") 




# look at hhp = Header Height Postion

table(HA$hhp)

qplot(hhp, data = HA, geom = "histogram", binwidth = 2)
qplot(hhp, data = HA, geom = "histogram", binwidth = 1) + facet_wrap(~ Combine)
qplot(hhp, data = HA, geom = "histogram", binwidth = 2) + facet_wrap(~ Combine, ncol = 1)
qplot(hhp, data = HA, geom = "histogram", binwidth = 2) + facet_grid(Combine ~ MS)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = hhp), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = hhp), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~Combine, ncol = 4)


ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = hhp), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +  
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5)), aes(x = lon, y = lat, color = hhp), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~Combine, ncol = 4)


ggmap(map) + 
  geom_point(data = subset(HA, ms %in% c(4, 5) & Combine == "Stocks #1"), 
             aes(x = lon, y = lat, color = hhp), size = I(1)) +
  labs(title = paste(plotTitle, "Machine States 4 & 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~Combine)


ggmap(map) + 
  geom_point(data = subset(HA, Combine == "Stocks #1"), 
             aes(x = lon, y = lat, color = hhp), size = I(3/2)) +
  labs(title = paste(plotTitle, "- Stocks #1"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ MS, ncol = 5)





# try to "fix" the combine differences

#fit <- gam(log(mf + 1) ~ Combine + s(lon, lat), data = subset(HA, ms %in% c(4, 5)))
#summary(fit)

#fit <- gam(log(mf) ~ Combine + s(lon, lat), data = subset(HA, ms %in% c(4, 5) & mf > 0))
#summary(fit)

HA2 <- subset(HA, ms %in% c(4, 5) & mf > 0)

fit <- gam(log(mf) ~ Combine + s(lon, lat), data = HA2)
summary(fit)

table(HA$Combine)

# 02/11/16
# try all 4 as the "base" combine and then see which one is closest to the overall mean
# write a function to do the weighted average and deviation from averaged 
# then see which combine has close to zero % deviation

# 02/11/16
# Federico recommended working with Yield and then calculating MF and PRO (02/10/16)
# He also recommended including moisture, but that was bad in 2014, so need to try with 2015 data
# Once get good Yield and resulting MF/PRO, create timeseries plots for PRO with basic lowess to see if that fixes
# the low PRO values pulling down the trendline

HA2$mf1 <- exp(predict(fit, data.frame(Combine   = factor("Stocks #1", levels = c("Stocks #1", "Stocks #2", "Stocks #3", "Stocks #4")), 
                                       lon = HA2$lon,
                                       lat  = HA2$lat), 
                                       se.fit = FALSE))

par(pty = "s")
with(HA2, plot(mf, mf1, col = "red", pch = 20, xlim = c(0, 14), ylim = c(0, 14)))
abline(0, 1, col = "black")

mfucf <- 10     # mass_flow_unit_correction_factor (convert from kg/m^2 to t/ha)
yul <-   20     # yield upper limit
pul <-  150     # prod_upper_limit (upper saturation of productvity in [t/h])
                # (compensate for insufficient delay mapping of mass flow vs. speed)

# calculate new yield value
HA2$denominator <- with(HA2, hwu*gpssp)
HA2$yield1 <- with(HA2, ifelse(denominator > 0, mfucf*3.6*mf1/denominator, NA))
HA2$yield1 <- with(HA2, ifelse(yield1 > yul, yul, yield1))

# calculate new pro value
HA2$pro1 <- 3.6*HA2$mf1
HA2$pro1 <- with(HA2, ifelse(pro1 > pul, pul, pro1))

with(HA2, plot(yield, yield1, col = "red", pch = 20, xlim = c(0, 20), ylim = c(0, 20)))
abline(0, 1, col = "black")

with(HA2, plot(pro, pro1, col = "red", pch = 20, xlim = c(0, 60), ylim = c(0, 60)))
abline(0, 1, col = "black")



HA1 <- subset(HA, ms %in% c(4, 5) & mf > 0)
fit <- gam(log(mf) ~ Combine + s(lon, lat), data = HA1) # only need to do this once
HA1$mf1 <- exp(predict(fit, data.frame(Combine   = factor("Stocks #1", levels = c("Stocks #1", "Stocks #2", "Stocks #3", "Stocks #4")), 
                                       lon = HA1$lon,
                                       lat  = HA1$lat), 
                                       se.fit = FALSE))

# data frame for Stocks # 2
HA2 <- subset(HA, ms %in% c(4, 5) & mf > 0)
HA2$mf1 <- exp(predict(fit, data.frame(Combine   = factor("Stocks #2", levels = c("Stocks #1", "Stocks #2", "Stocks #3", "Stocks #4")), 
                                       lon = HA2$lon,
                                       lat  = HA2$lat), 
                                       se.fit = FALSE))

# data frame for Stocks # 3
HA3 <- subset(HA, ms %in% c(4, 5) & mf > 0)
HA3$mf1 <- exp(predict(fit, data.frame(Combine   = factor("Stocks #3", levels = c("Stocks #1", "Stocks #2", "Stocks #3", "Stocks #4")), 
                                       lon = HA3$lon,
                                       lat  = HA3$lat), 
                                       se.fit = FALSE))

# data frame for Stocks # 4
HA4 <- subset(HA, ms %in% c(4, 5) & mf > 0)
HA4$mf1 <- exp(predict(fit, data.frame(Combine   = factor("Stocks #4", levels = c("Stocks #1", "Stocks #2", "Stocks #3", "Stocks #4")), 
                                       lon = HA4$lon,
                                       lat  = HA4$lat), 
                                       se.fit = FALSE))





calcYield <- function(data) {
  # calculate new mass flow value and productivity values
  mfucf <- 10     # mass_flow_unit_correction_factor (convert from kg/m^2 to t/ha)
  yul <-   20     # yield upper limit
  pul <-  150     # pro upper limit (upper saturation of productvity in [t/h])
                  # (compensate for insufficient delay mapping of mass flow vs. speed)
  
  data$denominator <- with(data, hwu*gpssp)
  data$yield1 <- with(data, ifelse(denominator > 0, mfucf*3.6*mf1/denominator, NA))
  data$yield1 <- with(data, ifelse(yield1 > yul, yul, yield1))
  
  data$pro1 <- 3.6*data$mf1
  data$pro1 <- with(data, ifelse(pro1 > pul, pul, pro1))
  data
}


HA1 <- calcYield(HA1)
HA2 <- calcYield(HA2)
HA3 <- calcYield(HA3)
HA4 <- calcYield(HA4)



yieldTable <- function(data, upLimit) {
  data2   <- subset(data, yield1 <= upLimit)
  Machine <- sort(unique(data2$Combine))
  Epochs  <- summaryBy(yield1 ~ Combine, data = data2, FUN = length)[2]
  AvgYld0 <- summaryBy(yield ~ Combine, data = data2, FUN = mean, na.rm = TRUE)[2]
  yield0  <- mean(data2$yield, na.rm = TRUE)
  pDev0   <- 100*(AvgYld0 - yield0)/AvgYld0
  span0   <- max(pDev0) - min(pDev0)
  AvgYld1 <- summaryBy(yield1 ~ Combine, data = data2, FUN = mean, na.rm = TRUE)[2]
  yield1  <- mean(data2$yield1, na.rm = TRUE)
  pDev1   <- 100*(AvgYld1 - yield1)/AvgYld1
  span1   <- max(pDev1) - min(pDev1)
  output  <- data.frame(Machine, Epochs, AvgYld0, pDev0, AvgYld1, pDev1)
  names(output) <- c("Machine", "Epochs", "AvgYld0", "pDev0", "AvgYld1", "pDev1")
  totals  <- c(NA, sum(Epochs), yield0, span0, yield1, span1)
  names(totals) <- c("Machine", "Epochs", "AvgYld0", "pDev0", "AvgYld1", "pDev1")
  output <- rbind(output, totals)
  output
}

C1 <- yieldTable(HA1, 7.5)
C2 <- yieldTable(HA2, 7.5)
C3 <- yieldTable(HA3, 7.5)
C4 <- yieldTable(HA4, 7.5)

C1
C2
C3
C4

C1[1, 5] 
C2[2, 5]
C3[3, 5]
C4[4, 5]

C1[1, 5] - C1[5, 3] 
C2[2, 5] - C2[5, 3]
C3[3, 5] - C3[5, 3]
C4[4, 5] - C4[5, 3]

# looks like Stocks #4 is the closest to the original overall Avg Yield (same as Yield based prediction)


# graphically show improvements/changes

# show density plots, color coded by combine

# need to make sure using the same X-axis scale for side-by-side comparisons

plotTitle <- "Mass Flow in Machine States 4 & 5"
ggplot(data = HA4, aes(x = mf, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Mass Flow (kg/s)") +
  scale_x_continuous(limits = c(0, 13)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))

plotTitle <- "Adjusted Mass Flow in Machine States 4 & 5"
ggplot(data = HA4, aes(x = mf1, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Mass Flow (kg/s)") +
  scale_x_continuous(limits = c(0, 13)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))


plotTitle <- "Yield in Machine States 4 & 5"
ggplot(data = HA4, aes(x = yield, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Yield (t/ha)") +
  scale_x_continuous(limits = c(0, 7.5)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))

plotTitle <- "Adjusted Yield in Machine States 4 & 5"
ggplot(data = HA4, aes(x = yield1, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Yield (t/ha)") +
  scale_x_continuous(limits = c(0, 7.5)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))


plotTitle <- "Productivity in Machine States 4 & 5"
ggplot(data = HA4, aes(x = pro, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Productivity (t/h)") +
  scale_x_continuous(limits = c(0, 50)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))

plotTitle <- "Adjusted Productivity in Machine States 4 & 5"
ggplot(data = HA4, aes(x = pro1, color = Combine)) + 
  geom_density(size = 1) +
  labs(title = plotTitle, x = "Productivity (t/h)") +
  scale_x_continuous(limits = c(0, 50)) +
  theme(legend.text  = element_text(size = 20), 
        legend.title = element_text(size = 20), 
        plot.title   = element_text(size = 20),
        axis.title.x = element_text(size = 15), 
        axis.text.x  = element_text(size = 15),
        axis.title.y = element_text(size = 10),
        axis.text.y  = element_text(size = 10))


plotTitle <- "Mass Flow in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 13),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Adjusted Mass Flow in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = mf1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 13),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

grid.arrange(p1, p2, ncol = 2)


plotTitle <- "Mass Flow in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 13),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

plotTitle <- "Adjusted Mass Flow in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = mf1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 13),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

grid.arrange(p1, p2, ncol = 2)


plotTitle <- "Adjusted Yield in Machine States 4 & 5"
ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = yield1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 


plotTitle <- "Yield in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

plotTitle <- "Adjusted Yield in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = yield1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

grid.arrange(p1, p2, ncol = 2)


plotTitle <- "Yield in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

plotTitle <- "Adjusted Yield in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = yield1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 7.5),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

grid.arrange(p1, p2, ncol = 2)


plotTitle <- "Productivity in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 50),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

plotTitle <- "Adjusted Productivity in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = pro1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 50),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) 

grid.arrange(p1, p2, ncol = 2)


plotTitle <- "Productivity in Machine States 4 & 5"
p1 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 50),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

plotTitle <- "Adjusted Productivity in Machine States 4 & 5"
p2 <- ggmap(map) + 
  geom_point(data = HA4, aes(x = lon, y = lat, color = pro1), size = I(1)) +
  labs(title = plotTitle, x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limit = c(0, 50),
                         guide = guide_colorbar(barwidth = 1, barheight = 40)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap(~ Combine)

grid.arrange(p1, p2, ncol = 2)


write.csv(C1, "C1_mf.csv", row.names = FALSE)
write.csv(C2, "C2_mf.csv", row.names = FALSE)
write.csv(C3, "C3_mf.csv", row.names = FALSE)
write.csv(C4, "C4_mf.csv", row.names = FALSE)
