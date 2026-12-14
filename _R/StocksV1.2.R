# StocksV1.2.R
# Robert A. Stevens
# 10/29/15
# Purpose:  Reproduce ISE charts and dig deeper to confirm insights

# To Do:
# 1. Reproduce charts for Field "5A"
# 2. map VIN to Cominbe Name
# 2. use facet_grid by combine ID to highlight differences
# 2. Apply script to other 7 fields to see if combine differnces are due to field
# 3. Explore data to see if differences are "real"


# load libraries/packages
library(RODBC)
library(ggplot2)    # Called by ggmap
library(ggmap)      # Used for Google Earth style plots
library(colorRamps) # for matlab.like(...)
library(RColorBrewer)

# define functions
clrs.spec <- colorRampPalette(rev(brewer.pal(11, "Spectral")))
clrs.hcl <- function(n) {
  hcl(h = seq(230, 0, length.out = n), 
      c = 60, l = seq(10, 90, length.out = n), 
      fixup = TRUE)
}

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
availData <- sqlQuery(conn, "describe dhvha01.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# R4 S680 combines
# 1H0S680STD0765216	Stocks #1
# 1H0S680SPD0765217	Stocks #2

# R4 S690 combines
# 1H0S690SVET765312 Stocks #3
# 1H0S690SLET765314	Stocks #4

allData <- sqlQuery(conn, 
                    "SELECT *
                    FROM   dhvha01.wds_full_processed_output
                    WHERE  serialnumber IN ('1H0S680STD0765216', '1H0S680SPD0765217', '1H0S690SVET765312', '1H0S690SLET765314')", 
                    believeNRows = FALSE)

DFnames <- names(allData)
DFnames <- gsub("wds_full_processed_output.", "", DFnames)
names(allData) <- DFnames

str(allData)
table(allData$field)

stocksField5A <- subset(allData, field == "5A")

table(as.character(stocksField5A$field)) # just to check - 44746 values

#write.csv(stocksField5A, "stocksField5A.csv", row.names = FALSE)

HA <- stocksField5A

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
# "Pebble Rd, Sharon Springs, KS 67758, USA"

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

#if(unique(HA$crop) == "Wheat") proMax <- 60
#else proMax <- 120 # for Corn but not others?

HA45 <- subset(HA, ms %in% c(4, 5))
proMax <- max(HA45$pro, na.rm = TRUE)

plotTitle <- "Stocks Field 5A"


# Development Insights: (slide 19)
#  1. Stocks 3 & 4 much lower and variable productivity than 1&2.  
#     Need to understand this.
#  2. Grain productivity scores are saturated at 100% for 3 of the 4 machines.  
#     Need better spread in scored grain productivity.
#  3. Cannot calculate versatility from current grain productivity score calculation.
#  4. Need to determine why the fuel efficiency score is concentrated in the tails
#  5. Grain productivity higher on MY13 S680’s compared to MY14 S690’s
#  6. MY13 S680’s more consistently loaded
#  7. Fuel consumption much worse on MY14 S690’s
#  8. Higher yield for machines #1 & 2 compared to #3 & 4.  
#     Ran similar ground speeds.  
#     Need to check mass flow calibrations.
#  9. MY14 RDP parameter has a saturated distribution near maximum
# 10. Much higher separator loss on MY14 machines
# 11. Less stable RDP on MY14 machines

#  1. Stocks 3 & 4 much lower and variable productivity than 1&2.  
#     Need to understand this. (slide 20)


ggplot(HA45, aes(x = DateTime, y = pro, color = Combine)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Date and Time", y = "Productivity (t/h)") +
  theme_bw() +
  geom_point(size = 2, alpha = I(1)) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_y_continuous(expand = c(0, 0))

ggplot(HA45, aes(x = DateTime, y = pro, color = Combine)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Date and Time", y = "Productivity (t/h)") +
  theme_bw() +
  geom_smooth(method = "loess", span = 0.333, fullrange = FALSE, 
              se = FALSE, na.rm = TRUE, size = I(2)) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, proMax))


#  2. Grain productivity scores are saturated at 100% for 3 of the 4 machines.  
#     Need better spread in scored grain productivity. (slide 21)


ggplot(HA45, aes(x = DateTime, y = gpscore, color = Combine)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Date and Time", y = "Productivity Score (%)") +
  theme_bw() +
  geom_point(size = 2, alpha = I(1)) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 101))

ggplot(HA45, aes(x = DateTime, y = gpscore, color = Combine)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Date and Time", y = "Productivity Score (%)") +
  theme_bw() +
  geom_smooth(method = "loess", span = 0.333, fullrange = FALSE, 
              se = FALSE, na.rm = TRUE, size = I(2)) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 101))

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = gpscore), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

#  3. Cannot calculate versatility from current grain productivity score calculation. (slide 22)


#  4. Need to determine why the fuel efficiency score is concentrated in the tails (slide 23)

# slide 22:  Fuel Efficiency Score Histogram

ggplot(HA45, aes(x = fescore, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Fuel Efficiency Score (%)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = fescore), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


#  5. Grain productivity higher on MY13 S680’s compared to MY14 S690’s (slide 24)

ggplot(HA45, aes(x = pro, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Productivity (t/h)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = pro), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


#  6. MY13 S680’s more consistently loaded (slide 25)

ggplot(HA45, aes(x = ep, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Power Utilization (kW)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = ep), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), 
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


#  7. Fuel consumption much worse on MY14 S690’s (slide 26)

ggplot(HA45, aes(x = fcih, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Fuel Consumption In Harvest (l/t)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) +
  scale_x_continuous(limits = c(0, 10))

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = fcih), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 10),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)



#  8. Higher yield for machines #1 & 2 compared to #3 & 4.  

# table HWI
with(HA, table(Combine, hwi)) # all 12.19

# table and map for HWU
with(HA, table(Combine, hwu)) 

HA$HWU <- as.factor(HA$hwu)
HA45$HWU <- as.factor(HA45$hwu)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = HWU), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = HWU), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

#     Need to check mass flow calibrations. (slide 26)
table(HA$ycf) # all 650
with(HA, table(Combine, ycf)) # all 650


# plot mf density plot and map - ms = 4-5

ggplot(HA45, aes(x = mf, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Mass Flow (kg/s)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = mf), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

# Ran similar ground speeds.
# plot gspsp density plot and map - ms = 4-5

ggplot(HA45, aes(x = gpssp, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "GPS Speed (kph)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = gpssp), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

# plot yield density plot and map - ms = 4-5

ggplot(HA45, aes(x = yield, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Yield (t/ha)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) +
  scale_x_continuous(limits = c(0, 5))

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = yield), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64), limits = c(0, 5),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


#  9. MY14 RDP parameter has a saturated distribution near maximum (slide 27)


ggplot(HA, aes(x = rdp, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle), x = "Rotor Drive Pressure (mV)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggplot(HA45, aes(x = rdp, color = Combine)) + 
  geom_density(size = I(3/2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Rotor Drive Pressure (mV)") +
  theme_bw() +
  geom_hline(yintercept = 0, color = "grey", size = I(3/2)) 

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = rdp), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


# 10. Much higher separator loss on MY14 machines (slide 28)

ggplot(data = HA, aes(x = pro, y = csp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle), x = "Grain Productivity (t/h)", y = "Combined Separator Loss (count/s)") +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(data = HA45, aes(x = pro, y = csp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Grain Productivity (t/h)", 
       y = "Combined Separator Loss (count/s)") +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(data = HA, aes(x = pro, y = csp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle), x = "Grain Productivity (t/h)", y = "Combined Separator Loss (count/s)") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  facet_wrap( ~ Combine, ncol = 2)


ggplot(data = HA45, aes(x = pro, y = csp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Grain Productivity (t/h)", 
       y = "Combined Separator Loss (count/s)") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  facet_wrap( ~ Combine, ncol = 2)

# make a countour version, like with fuzzy tuning with FCIH vs PRO

ggplot(data = HA45, aes(x = pro, y = csp)) +
  stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
  scale_fill_gradientn(colours = c("grey", rev(clrs.hcl(100))),
                       guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), 
       x = "Productivity (t/h)",
       y = "Combined Separator Loss (count/s)") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  facet_wrap( ~ Combine, ncol = 2)

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = csp), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)



# 11. Less stable RDP on MY14 machines (slide 29)
# slide 29:  Grain Productivity vs. Rotor Drive Pressure

ggplot(data = HA, aes(x = pro, y = rdp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle), x = "Grain Productivity (t/h)", y = "Rotor Drive Pressure (mV)") +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(data = HA45, aes(x = pro, y = rdp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Grain Productivity (t/h)", y = "Rotor Drive Pressure (mV)") +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(data = HA, aes(x = pro, y = rdp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle), x = "Grain Productivity (t/h)", y = "Rotor Drive Pressure (mV)") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  facet_wrap( ~ Combine, ncol = 2)


ggplot(data = HA45, aes(x = pro, y = rdp, color = Combine)) + 
  geom_point(size = I(2)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Grain Productivity (t/h)", y = "Rotor Drive Pressure (mV)") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  facet_wrap( ~ Combine, ncol = 2)

# make a countour version, like with fuzzy tuning with FCIH vs PRO

ggplot(data = HA45, aes(x = pro, y = rdp)) +
  stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
  scale_fill_gradientn(colours = c("grey", rev(clrs.hcl(100))),
                       guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), 
       x = "Productivity (t/h)",
       y = "Rotor Drive Pressure (mV)") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  facet_wrap( ~ Combine, ncol = 2)


# context charts - MS
# looks incorrect for #1 and #2 - no headland turns like #3 and #4
# and #1 and #2 harvest the same edges?

HA$MS <- as.factor(HA$ms)
HA45$MS <- as.factor(HA45$ms)

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))

ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)

ggmap(map) + 
  geom_point(data = HA45, aes(x = lon, y = lat, color = MS), size = I(1)) +
  labs(title = paste(plotTitle, "- Machine State = 4 or 5"), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY)) +
  facet_wrap( ~ Combine, ncol = 2)


ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = a), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  scale_colour_gradientn(colours =  terrain.colors(10),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))


ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))


ggmap(map) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = Combine), size = I(1)) +
  labs(title = paste(plotTitle), x = "Longitude", y = "Latitude") +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  scale_x_continuous(limits = c(minX, maxX)) +
  scale_y_continuous(limits = c(minY, maxY))


# confirm gain loss values are missing (RC1 not updated?)

summary(subset(HA, Combine == "Stocks #1")$csl) # all 19379 NA
summary(subset(HA, Combine == "Stocks #2")$csl) # all 14166 NA
summary(subset(HA, Combine == "Stocks #3")$csl)
summary(subset(HA, Combine == "Stocks #4")$csl)


summary(subset(HA, Combine == "Stocks #1")$csp) # all 19379 NA
summary(subset(HA, Combine == "Stocks #2")$csp) # all 14166 NA
summary(subset(HA, Combine == "Stocks #3")$csp)
summary(subset(HA, Combine == "Stocks #4")$csp)



# need to add observations to each slide

summary(HA$DateTime)
min(HA$DateTime)
max(HA$DateTime)
