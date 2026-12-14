# smoothProtoV4.0.R
# Robert A. Stevens
# 11/12/15
# Purpose: Prototype times series plots with loess for Tableau implementation
#          using fields selected for Predicted Yield study

# Revisions:
# 1. Created time series plots adjusted for time zone
# 2. Added adjustable loess span value (e.g. 0.25)
# 3. Determined whether to predict all points (if no gaps) vs. a range of points (if gaps)

# TO DO:
# 1. create plots 1 for each day x # of days (after time zone adjustment)
# 2. create plots 1 for each week x # of weeks - breaks for each day
# 3. create plots 1 for each month x # months - breaks for each week and day?
# 4. create plots 1 for entire season - breaks for each month, week and day?
# 5. repeat for each combine in fleet
# 6. then show each combine side-by-side (smoothed lines only - no dots?)
# 7. identify and extract individual passes for Jim Phelan


library(RODBC)
library(ggplot2)
library(plyr) # for 'arrange' function to sort dataframe
library(zoo) # for 'rollapply' function
library(quantreg) # for "lprq" - locally polynomial quantile regression
library(splines) # "bs" B-spline function
library(maps)        # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(ggmap)       # Used for Google Earth style plots
library(colorRamps)  # for matlab.like(...)

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe dhvha01.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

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

# define functions



X923 <- sqlQuery(conn, 
                 "SELECT *
                  FROM   dhvha01.wds_full_processed_output
                  WHERE  serialnumber = '1H0S690EACF082923'", 
                 believeNRows = FALSE)

dim(X923) # 183243    124 on 9/10/15 & 11/12/15

DFnames <- names(X923)
DFnames <- gsub("wds_full_processed_output.", "", DFnames)
names(X923) <- DFnames

table(X923$field) # 

plotTitle <- "X82E-923"
ggplot(X923, aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

plotTitle <- "X82E-923"
ggplot(subset(X923, lon < 5), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
# Acres Wheat 1, Acres Wehat 2, Acres Wheat 3, and Unknown (transport)

plotTitle <- "X82E-923"
ggplot(subset(X923, lon > 5), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
# Field_x82_1, Field_x82_2, Field_x82_3, Field_x82_4, and Unknown (transport)



plotTitle <- "X82E-923"
ggplot(subset(X923, substr(field, 1, 5) == "Acres"), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

plotTitle <- "X82E-923"
ggplot(subset(X923, substr(field, 1, 5) != "Acres"), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

plotTitle <- "X82E-923"
ggplot(subset(X923, substr(field, 1, 5) == "Field"), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

plotTitle <- "X82E-923"
ggplot(subset(X923, substr(field, 1, 7) == "Unknown"), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))


plotTitle <- "X82E-923"
ggplot(subset(X923, field == "Field_x82_3"), aes(x = lon, y = lat, color = field)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))


X923$model <- with(X923, substr(serialnumber, 4, 7))
X923$crop <- rep(NA, length(X923$hmcid))
X923$crop[X923$hmcid %in% Barley  ] <- "Barley"
X923$crop[X923$hmcid %in% Canola  ] <- "Canola"
X923$crop[X923$hmcid %in% Corn    ] <- "Corn"
X923$crop[X923$hmcid %in% Soybeans] <- "Soybeans"
X923$crop[X923$hmcid %in% Wheat   ] <- "Wheat"
X923$crop[X923$hmcid %in% Popcorn ] <- "Popcorn"
X923$crop[X923$hmcid %in% Oats    ] <- "Oats"
X923$crop[X923$hmcid %in% Sunflow ] <- "Sunflow"
X923$crop[X923$hmcid %in% EdiBeans] <- "EdiBeans"


table(X923$gpsy) # all "2014'

table(X923$gpss) # max = 59.75

# might have to add logic to increment Min, Hour, Day if encounter 59.5 or 59.75 and round up - truncate for now
#Befort$gpss2 <- trunc(Befort$gpss)

# create DateTime and Date
X923$DateTime <-with(X923, .POSIXct(ISOdatetime(gpsy, gpsm, gpsd, gpsh, gpsmi, gpss, tz = "GMT"), tz = "Europe/Germay"))

X923 <- arrange(X923, DateTime) # Sort by DateTime (just to make sure in order)

X923$Date <- as.Date(X923$DateTime,  tz = "Europe/Germay")
X923$Date2 <- as.character(X923$Date,  tz = "Europe/Germay")
X923$field <- as.character(X923$field) # change from factor to character

table(X923$serialnumber) # 1H0S690EACF082923 (just checking)

Field_x82_3 <- subset(X923, field == "Field_x82_3")

sort(unique(Field_x82_3$Date2)) # used for subsetting
#[1] "2014-08-02" "2014-08-05" "2014-08-06" "2014-08-07" "2014-08-08" "2014-08-09" "2014-08-17"

# explore the data - first with GIS plots with covariates - yield, pro, ms, speed, acceleration...

plotTitle <- "X82E-923 Field Field_x82_3"
ggplot(Field_x82_3, aes(x = lon, y = lat)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map()

Field_x82_3$MS <- as.factor(Field_x82_3$ms)

ggplot(Field_x82_3, aes(x = lon, y = lat, color = Date2)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(Field_x82_3, aes(x = lon, y = lat, color = MS)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(Field_x82_3, aes(x = lon, y = lat, color = gpssp)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(Field_x82_3, aes(x = lon, y = lat, color = yield)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(Field_x82_3, aes(x = lon, y = lat, color = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


ggplot(Field_x82_3, aes(x = gpssp, y = yield, color = MS)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  theme(aspect.ratio = 1)

ggplot(Field_x82_3, aes(x = gpssp, y = pro, color = MS)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  theme(aspect.ratio = 1)

ggplot(Field_x82_3, aes(x = yield, y = pro, color = MS)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  theme(aspect.ratio = 1)


ggplot(Field_x82_3, aes(x = gpssp, y = yield, color = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme(aspect.ratio = 1)

ggplot(Field_x82_3, aes(x = gpssp, y = pro, color = yield)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme(aspect.ratio = 1)

ggplot(Field_x82_3, aes(x = yield, y = pro, color = gpss)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme(aspect.ratio = 1)

ggplot(Field_x82_3, aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))


# Date2 = "2014-08-02" "2014-08-05" "2014-08-06" "2014-08-07" "2014-08-08" "2014-08-09" "2014-08-17"

ggplot(subset(Field_x82_3, Date2 == "2014-08-02"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-05"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-06"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-07"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-08"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-09"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
# this date "2014-08-17" looks to be the most continous collection of data

plotTitle <- "X82E-923 Field Field_x82_3 on 2014-08-17"
ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = lon, y = lat)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map()

ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = DateTime, y = pro, color = gpssp)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = DateTime, y = pro, color = yield)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & yield > 5), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "yield > 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))


ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & yield > 5), aes(x = DateTime, y = pro, color = yield)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "yield > 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = DateTime, y = pro, color = cb)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(2), alpha = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = DateTime, y = cb, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(X923, aes(x = yield2, y = yield)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  theme(aspect.ratio = 1)
with(X923, cor(yield2, yield, use = "complete.obs"))

ggplot(X923, aes(x = 3.6*mf, y = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  theme(aspect.ratio = 1)

ggplot(X923, aes(x = pro2, y = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  theme(aspect.ratio = 1)
with(X923, cor(pro2, pro, use = "complete.obs"))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = lon, y = lat, color = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17"), aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = pro)) + 
  geom_point(alpha = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & MS %in% c(4, 5)), aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & MS %in% c(4, 5)), aes(x = lon, y = lat, color = yield)) + 
  geom_point(alpha = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


# looks at change in heading:  vtCOPBRCompasBearing = CB

ggplot(subset(Field_x82_3, Date2 == "2014-08-17" & MS %in% c(4, 5)), aes(x = lon, y = lat, color = cb)) + 
  geom_path(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


# http://www.movable-type.co.uk/scripts/latlong.html

heading <- function(lon1, lat1, lon2, lat2){
  atan2(cos(lat1)*sin(lat2) - sin(lat1)*cos(lat2)*cos(lon2 - lon1), sin(lon2 - lon1)*cos(lat2))
}

#heading <- function(lon1, lat1, lon2, lat2){
#  atan2(sin(lon2 - lon1)*cos(lat2), cos(lat1)*sin(lat2) - sin(lat1)*cos(lat2)*cos(lon2 - lon1))
#}

# https://www.dougv.com/2009/07/calculating-the-bearing-and-compass-rose-direction-between-two-latitude-longitude-coordinates-in-php/
#rad2deg <- function(x) {x*pi/180}
#deg2rad <- function(x) {x*180/pi}
#heading <- function(lon1, lat1, lon2, lat2){
#  (rad2deg(atan2(sin(deg2rad(lon2) - deg2rad(lon1))*cos(deg2rad(lat2)), 
#                 cos(deg2rad(lat1))*sin(deg2rad(lat2)) - sin(deg2rad(lat1))*cos(deg2rad(lat2))*cos(deg2rad(lon2) - deg2rad(lon1)))) + 360) %% 360;
#}

#http://www.igismap.com/formula-to-find-bearing-or-heading-angle-between-two-points-latitude-longitude/
a2r <- pi/180
heading <- function(lon1, lat1, lon2, lat2){
  X <- cos(a2r*lon2)*sin(a2r*(lat2 - lat1))
  Y <- cos(a2r*lon1)*sin(a2r*lon2) - sin(a2r*lon1)*cos(a2r*lon2)*cos(a2r*(lat2 - lat1))
  B <- atan2(X, Y)/a2r
  B 
}
heading(39.099912, -94.581213, 38.627089, -90.200203) # 96.51262 - correct

summary(with(Field_x82_3, cbind(lon, lat, cb)))
head(with(subset(Field_x82_3, Date2 == "2014-08-17"), cbind(lon, lat, cb)))

dim(Field_x82_3)
min(Field_x82_3$lon)
max(Field_x82_3$lon)
min(Field_x82_3$lat)
max(Field_x82_3$lat)

heading(13.50689, 53.51163, 13.50689, 53.51163)

Ncb <- length(Field_x82_3$cb)
Field_x82_3$beta <- rep(0, Ncb)
for(i in 2:Ncb) Field_x82_3$beta[i] <- with(Field_x82_3, heading(lon[i - 1], lat[i - 1], lon[i], lat[i]))

library(rpart)
set.seed(123)
rpData <- subset(Field_x82_3, Date2 == "2014-08-17")
rpData[c("pro", "yield", "tv", "co2", "fcih", "sessionid", "hfe", "fescore", "opscore", "gpscore", "farm", "fc", "DateTime", "lon", "lat",
         "she", "pye", "re", "gpsmi", "ws", "upd", "eh")] <- list(NULL)
rpData.rp <- rpart(mf ~ ., data = rpData, cp = 1e-3)
plotcp(rpData.rp)
rpData.rp

# indicate relationships to:  rdp, cs, rs, gtfl, a, ep, rl0, rl1, plcs, gpssp (~ ws)
# need to show lat/log with mf, pro, yield, MS (factor), gspsp, hwu (factor?)
# need detlas for cb, gpssp, a
# show for all MS and just MS 4 or 5 - check with table
# show with and without pro = 0? (later when smoothing?)
  

with(subset(Field_x82_3, Date2 == "2014-08-17"), table(ms))
with(subset(Field_x82_3, Date2 == "2014-08-17" & MS %in% c(4, 5)), table(ms)) # works

plotData <- subset(Field_x82_3, Date2 == "2014-08-17")

# make 1st deriviates - for EDA 

subAngle <- function(A1, A2) {
  res <- (A2 - A1) %% 360
  if(res > 180) res <- -(360 - res)
  res
}
Ncb <- length(plotData$cb)
Ncb
plotData$dcb <- rep(0, Ncb)
for(i in 2:Ncb) plotData$dcb[i] <- with(plotData, subAngle(cb[i - 1], cb[i]))
plotData$accel <-c(0, diff(plotData$gpssp, 1)) # delta Speed = acceleration
plotData$dAlt <-c(0, diff(plotData$a, 1)) # delta Altitude


plotTitle <- "X82E-923 Field Field_x82_3 on 2014-08-17"

ggplot(plotData,  aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map1.tiff")

ggplot(subset(plotData, MS %in% c(4, 5)),  aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map2.tiff")

# determine the row numbers for the rectangle in the middle so we can zoom in on that and ignore the perimeter and "island"
# this will spread out the time series plots later
# and make ts for cb, dcb, speed, accel, a and dAlt color coded by pro to show high regions on flat spots


focus <- subset(plotData, lat > 53.5115 & lat < 53.5135)

ggplot(focus,  aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map1.tiff")

ggplot(subset(focus, MS %in% c(4, 5)),  aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map2.tiff")

ggplot(plotData, aes(x = DateTime, y = mf, color = gpssp)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(focus, aes(x = DateTime, y = mf, color = gpssp)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

min(focus$DateTime)
max(focus$DateTime)

focus$index <- 1:length(focus$DateTime)

ggplot(focus,  aes(x = lon, y = lat, color = index)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus, index > 2300),  aes(x = lon, y = lat, color = index)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = mf)) + 
  geom_point(alpha = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = mf)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = mf)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-mf-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = pro)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = pro)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-yield-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-yield-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = gpssp)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gpssp-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = gpssp)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gpssp-map2.tiff")


focus$HWU <- as.factor(focus$hwu)

ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = HWU)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-hwu-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = HWU)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-hwu-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = MS)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-ms-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = MS)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-ms-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = cb)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-cb-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = cb)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-cb-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = dcb)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dcb-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = dcb)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dcb-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = accel)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-accel-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = accel)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-accel-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = a)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-a-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = a)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-a-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = dAlt)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dAlt-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = dAlt)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dAlt-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = rdp)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rdp-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = rdp)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rdp-map2.tiff")


# rs plots

ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = rs)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = rs)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-map2.tiff")

# es plots

ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = es)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = es)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = gtfl)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gtfl-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = gtfl)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gtfl-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = ep)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ep-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = ep)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ep-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = rl0)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl0-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = rl0)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl0-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = rl1)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl1-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = rl1)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl1-map2.tiff")


ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = plcs)) + 
  geom_point(size = I(1)) +
  labs(title = plotTitle) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-plcs-map1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = plcs)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-plcs-map2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = yield)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-yield-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = yield)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-yield-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = gpssp)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-gpssp-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = gpssp)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-gpssp-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = HWU)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-pro-hwu-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = HWU)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-pro-hwu-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-pro-ms-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = MS)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  guides(colour = guide_legend(override.aes = list(size = 10)))
ggsave("Fieldx82-3-pro-ms-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = cb)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-cb-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = cb)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-cb-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = dcb)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-dcb-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = dcb)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-dcb-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = accel)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-accel-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = accel)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-accel-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = a)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-a-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = a)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-a-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = dAlt)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-dAlt-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = dAlt)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-dAlt-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = rdp)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rdp-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = rdp)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rdp-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = gtfl)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-gtfl-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = gtfl)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-gtfl-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = ep)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-ep-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = ep)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-ep-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = rl0)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rl0-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = rl0)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rl0-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = rl1)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rl1-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = rl1)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-rl1-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = pro, color = plcs)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-plcs-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = pro, color = plcs)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-pro-plcs-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = yield, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "yield") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-yield-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = yield, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "yield") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-yield-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = gpssp, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "gpssp") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gpssp-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = gpssp, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "gpssp") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gpssp-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = hwu, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "hwu") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-hwu-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = hwu, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "hwu") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-hwus-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = ms, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "ms") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ms-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = ms, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "ms") +
  geom_line(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ms-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = cb, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "cb") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-cb-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = cb, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "cb") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-cb-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = dcb, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "dcb") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dcb-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = dcb, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "dcb") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dcb-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = accel, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "accel") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-accel-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = accel, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "accel") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-accel-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = a, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "a") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-a-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = a, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "a") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-a-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = dAlt, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "dAlt") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dAlt-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = dAlt, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "dAlt") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-dAlt-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = rdp, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "rdp") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rdp-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = rdp, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "rdp") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rdp-pro-ts2.tiff")


# rs plots

ggplot(subset(focus, index > 2375), aes(x = DateTime, y = rs, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "rs") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-pro-ts1.tiff")

ggplot(subset(focus, index > 2375), aes(x = DateTime, y = rs, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "rs") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(1025, 1100)) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-pro-ts1a.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = rs, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "rs") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-pro-ts2.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = rs, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "rs") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(1025, 1100)) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rs-pro-ts2a.tiff")


library(rpart)
library(rpart.plot) # Improves the rpart plots
set.seed(123)
rs.rp <- rpart(pro ~ rs, subset(focus, index > 2375 & MS %in% c(4, 5) & rs > 1025 & rs < 1100), cp = 1e-3)
plotcp(rs.rp)
rs.rpp <- prune(rs.rp, cp = 0.0038)
rs.rpp
plot(rs.rpp)
text(rs.rpp)
# make "pretty"

prpTitle <- "rpart Results for Productivity (t/h) with Rotor Speed (rpm)"
prp(rs.rpp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", branch.lty = 3, 
    main = prpTitle)

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5) & rs > 1025 & rs < 1100), aes(x = rs, y = pro)) +
  scale_x_continuous() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Rotor Speed (rpm)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(0, 50)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  geom_vline(aes(xintercept = 1072.5), color = "red", size = I(1/2)) 
ggsave("Fieldx82-3-rs-pro1.tiff")


ggplot(subset(focus, index > 2375 & MS %in% c(4, 5) & rs > 1025 & rs < 1100), aes(x = rs, y = pro)) +
  scale_x_continuous() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Rotor Speed (rpm)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(0, 50)) +
  geom_smooth(method = lm, fill = "blue", colour = "darkblue", size = 2) +
  geom_vline(aes(xintercept = 1072.5), color = "red", size = I(1/2)) 
ggsave("Fieldx82-3-rs-pro2.tiff")

# go to original script to plot smoother with and without rs > 1072.5 data

plot(pro ~ DateTime, data = subset(focus, index > 2375 & MS %in% c(4, 5)), pch = 20, col = "grey", cex = 0.5, ylim = c(0, 60),
     xlab = "Time (tz = Europe/Germany)",
     ylab = "Productivity (t/h)",
     main = paste(plotTitle, "MS = 4 or 5"))

testData <- subset(focus, index > 2375 & MS %in% c(4, 5))

testData$x <- 1:length(testData$DateTime)

pro.lo <- loess(pro ~ x, testData, span = 0.2)
testData$lo <- predict(pro.lo, data.frame(x = testData$x), se = FALSE)
lines(lo ~ DateTime, data = testData, lwd = 2, col = "black")

testData2 <- subset(testData, rs > 1025 & rs < 1072.5)
pro.lo <- loess(pro ~ x, testData2, span = 0.2)
testData2$lo <- predict(pro.lo, data.frame(x = testData2$x), se = FALSE)
lines(lo ~ DateTime, data = testData2, lwd = 2, col = "red")

testData3 <- subset(testData, rs > 1025 & rs < 1064.5)
pro.lo <- loess(pro ~ x, testData3, span = 0.2)
testData3$lo <- predict(pro.lo, data.frame(x = testData3$x), se = FALSE)
lines(lo ~ DateTime, data = testData3, lwd = 2, col = "blue")


# es plots

ggplot(subset(focus, index > 2375), aes(x = DateTime, y = es, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-pro-ts1.tiff")

ggplot(subset(focus, index > 2375), aes(x = DateTime, y = es, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(2050, 2150)) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-pro-ts1a.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = es, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-pro-ts2.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = es, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(2050, 2150)) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-es-pro-ts2a.tiff")



ggplot(subset(focus, index > 2375), aes(x = DateTime, y = gtfl, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "gtfl") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gtfl-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = gtfl, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "gtfl") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-gtfl-pro-ts2.tiff")

# ep plots

ggplot(subset(focus, index > 2375), aes(x = DateTime, y = ep, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "ep") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ep-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = ep, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "ep") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ep-pro-ts2.tiff")


library(rpart)
library(rpart.plot) # Improves the rpart plots
set.seed(123)
ep.rp <- rpart(pro ~ ep, subset(focus, index > 2375 & MS %in% c(4, 5)), cp = 1e-3)
plotcp(ep.rp)
ep.rpp <- prune(ep.rp, cp = 0.0044)
ep.rpp
plot(ep.rpp)
text(ep.rpp)
# make "pretty"

prpTitle <- "rpart Results for Productivity (t/h) with Engine Power (KW)"
prp(ep.rpp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", branch.lty = 3, 
    main = prpTitle)

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = ep, y = pro)) +
  scale_x_continuous() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Engine Power (KW)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(0, 50)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  geom_vline(aes(xintercept = 272.81), color = "red", size = I(1/2)) 
ggsave("Fieldx82-3-ep-pro1.tiff")


ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = ep, y = pro)) +
  scale_x_continuous() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Engine Power (KW)", y = "Productivity (t/h)") +
  geom_point(size = I(1)) +
  scale_y_continuous(lim = c(0, 50)) +
  geom_smooth(method = lm, fill = "blue", colour = "darkblue", size = 2) +
  geom_vline(aes(xintercept = 272.81), color = "red", size = I(1/2)) 
ggsave("Fieldx82-3-ep-pro2.tiff")

# go to original script to plot smoother with and without rs > 1072.5 data

plot(pro ~ DateTime, data = subset(focus, index > 2375 & MS %in% c(4, 5)), pch = 20, col = "grey", cex = 0.5, ylim = c(0, 60),
     xlab = "Time (tz = Europe/Germany)",
     ylab = "Productivity (t/h)",
     main = paste(plotTitle, "MS = 4 or 5"))

testData <- subset(focus, index > 2375 & MS %in% c(4, 5))

testData$x <- 1:length(testData$DateTime)

pro.lo <- loess(pro ~ x, testData, span = 0.2)
testData$lo <- predict(pro.lo, data.frame(x = testData$x), se = FALSE)
lines(lo ~ DateTime, data = testData, lwd = 2, col = "black")

testData2 <- subset(testData, ep >= 272.81)
pro.lo <- loess(pro ~ x, testData2, span = 0.2)
testData2$lo <- predict(pro.lo, data.frame(x = testData2$x), se = FALSE)
lines(lo ~ DateTime, data = testData2, lwd = 2, col = "red")

testData3 <- subset(testData, ep >= 328.215)
pro.lo <- loess(pro ~ x, testData3, span = 0.2)
testData3$lo <- predict(pro.lo, data.frame(x = testData3$x), se = FALSE)
lines(lo ~ DateTime, data = testData3, lwd = 2, col = "blue")


ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = ep, y = rs, color = pro)) +
  scale_x_continuous(lim = c(50, 450)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Engine Power (KW)", y = "Rotor Speed (rpm)") +
  geom_point(size = I(2)) +
  scale_y_continuous(lim = c(1050, 1100)) +
  geom_smooth(method = lm, fill = "blue", colour = "darkblue", size = 2) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-ep-rs2.tiff")



library(rpart)
library(rpart.plot) # Improves the rpart plots
set.seed(123)
eprs.rp <- rpart(pro ~ ep + rs, subset(focus, index > 2375 & MS %in% c(4, 5) & rs > 1050 & rs < 1100), cp = 1e-3)
plotcp(eprs.rp)
eprs.rpp <- prune(eprs.rp, cp = 0.0035)
eprs.rpp
#plot(eprs.rpp)
#text(eprs.rpp)
# make "pretty"

prpTitle <- "rpart Results for Productivity (t/h) with Engine Power (KW) and Rotor Speed (rpm)"
prp(eprs.rpp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", branch.lty = 3, 
    main = prpTitle)


ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = ep, y = rs, color = pro)) +
  scale_x_continuous(lim = c(50, 450)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Engine Power (KW)", y = "Rotor Speed (rpm)") +
  geom_point(size = I(2)) +
  scale_y_continuous(lim = c(1050, 1100)) +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  geom_hline(aes(yintercept = 1072.5), color = "black", size = I(1/2)) +
  geom_hline(aes(yintercept = 1077.5), color = "black", size = I(1/2)) +
  geom_hline(aes(yintercept = 1064.5), color = "black", size = I(1/2)) +
  geom_hline(aes(yintercept = 1067.5), color = "black", size = I(1/2)) +
  geom_hline(aes(yintercept = 1060.5), color = "black", size = I(1/2)) +
  geom_vline(aes(xintercept = 264.61), color = "black", size = I(1/2)) +
  geom_vline(aes(xintercept = 272.81), color = "black", size = I(1/2)) +
  geom_vline(aes(xintercept = 301.255), color = "black", size = I(1/2)) +
  geom_vline(aes(xintercept = 265.05), color = "black", size = I(1/2)) +
  geom_vline(aes(xintercept = 336.415), color = "black", size = I(1/2)) 
ggsave("Fieldx82-3-ep-rs3.tiff")



ggplot(subset(focus, index > 2375), aes(x = DateTime, y = rl0, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "rl0") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl0-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = rl0, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "rl0") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl0-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = rl1, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "rl1") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl1-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = rl1, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "rl1") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-rl1-pro-ts2.tiff")


ggplot(subset(focus, index > 2375), aes(x = DateTime, y = plcs, color = pro)) +
  scale_x_datetime() +
  labs(title = plotTitle, x = "Time (tz = Europe/Germany)", y = "plcs") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-plcs-pro-ts1.tiff")

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)), aes(x = DateTime, y = plcs, color = pro)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "plcs") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))
ggsave("Fieldx82-3-plcs-pro-ts2.tiff")


# save for Sebastian to investigate
write.csv(subset(focus, index > 2375 & MS %in% c(4, 5)), "field_82_3.csv", row.names = FALSE)

with(subset(focus, index > 2375), table(crop))
with(X923, table(crop))

plotTitle <- "X82E-923 Field Field_x82_3 (Wheat)"


qplot(HWU, mf, data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-mf-all-1.tiff")

qplot(HWU, log(mf + 1), data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-mf-all-2.tiff")

qplot(HWU, mf, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-mf-45-1.tiff")

qplot(HWU, log(mf + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-mf-45-2.tiff")


qplot(HWU, pro, data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-pro-all-1.tiff")

qplot(HWU, log(pro + 1), data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-pro-all-2.tiff")

qplot(HWU, pro, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-pro-45-1.tiff")

qplot(HWU, log(pro + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-pro-45-2.tiff")


qplot(HWU, yield, data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-yield-all-1.tiff")

qplot(HWU, log(yield + 1), data = subset(focus, index > 2375), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-yield-all-2.tiff")

qplot(HWU, yield, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-yield-45-1.tiff")

qplot(HWU, log(yield + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Fieldx82-hwu-yield-45-2.tiff")


plotTitle <- "X82E-923 All Fields with Crop = Wheat"
X923$HWU <- as.factor(X923$hwu)
X923$MS <- as.factor(X923$ms)

qplot(HWU, mf, data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-mf-all-1.tiff")

qplot(HWU, log(mf + 1), data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-mf-all-2.tiff")

qplot(HWU, mf, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-mf-45-1.tiff")

qplot(HWU, log(mf + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-mf-45-2.tiff")

qplot(HWU, pro, data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-pro-all-1.tiff")

qplot(HWU, log(pro + 1), data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-pro-all-2.tiff")

qplot(HWU, pro, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-pro-45-1.tiff")

qplot(HWU, log(pro + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-pro-45-2.tiff")


qplot(HWU, yield, data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-yield-all-1.tiff")

qplot(HWU, log(yield + 1), data = subset(X923, crop = "Wheat"), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-yield-all-2.tiff")

qplot(HWU, yield, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-yield-45-1.tiff")

qplot(HWU, log(yield + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom="boxplot") +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)")
ggsave("X923Wheat-hwu-yield-45-2.tiff")


# now try smoothing

plotTitle <- "X82E-923 Field Field_x82_3 (Wheat)"


qplot(hwu, mf, data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-mf-all-1s.tiff")

qplot(hwu, log(mf + 1), data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-mf-all-2s.tiff")

qplot(hwu, mf, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-mf-45-1s.tiff")

qplot(hwu, log(mf + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-mf-45-2s.tiff")


qplot(hwu, pro, data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-pro-all-1s.tiff")

qplot(hwu, log(pro + 1), data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-pro-all-2s.tiff")

qplot(hwu, pro, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-pro-45-1s.tiff")

qplot(hwu, log(pro + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-pro-45-2s.tiff")


qplot(hwu, yield, data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-yield-all-1s.tiff")

qplot(hwu, log(yield + 1), data = subset(focus, index > 2375), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-yield-all-2s.tiff")

qplot(hwu, yield, data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-yield-45-1s.tiff")

qplot(hwu, log(yield + 1), data = subset(focus, index > 2375 & MS %in% c(4, 5)), geom = "point", alpha = I(1/10)) +
  geom_smooth(method = loess, span = 1, fill = "blue", colour = "darkblue", size = 2) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  theme_bw() 
ggsave("X923Fieldx82-hwu-yield-45-2s.tiff")


plotTitle <- "X82E-923 All Fields with Crop = Wheat"


qplot(hwu, mf, data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-mf-all-1s.tiff")

qplot(hwu, log(mf + 1), data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-mf-all-2s.tiff")

qplot(hwu, mf, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-mf-45-1s.tiff")

qplot(hwu, log(mf + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-mf-45-2s.tiff")


qplot(hwu, pro, data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-pro-all-1s.tiff")

qplot(hwu, log(pro + 1), data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-pro-all-2s.tiff")

qplot(hwu, pro, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-pro-45-1s.tiff")

qplot(hwu, log(pro + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-pro-45-2s.tiff")


qplot(hwu, yield, data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-yield-all-1s.tiff")

qplot(hwu, log(yield + 1), data = subset(X923, crop = "Wheat"), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = All"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-yield-all-2s.tiff")

qplot(hwu, yield, data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-yield-45-1s.tiff")

qplot(hwu, log(yield + 1), data = subset(X923, crop = "Wheat" & MS %in% c(4, 5)), geom = c("point", "smooth"), alpha = I(1/10)) +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Header Width In Use (m)") +
  stat_smooth(fill = "blue", colour = "darkblue", size = 2) +
  theme_bw()
ggsave("X923Wheat-hwu-yield-45-2s.tiff")


# http://blog.revolutionanalytics.com/2015/09/interpolation-and-smoothing-functions-in-base-r.html

datData <- subset(testData, !is.na(pro))

n <- length(datData$DateTime)

dat <- data.frame(
  x = 1:n,
  y = datData$pro,
  DateTime = datData$DateTime
)

str(dat)

approxData <- data.frame(
  with(dat, approx(x, y, xout = seq(1, n, by = 1), method = "linear")),
  method = "approx()",
  DateTime = datData$DateTime
)
str(approxData)


splineData <- data.frame(
  with(dat, spline(x, y, xout = seq(1, n, by = 1))),
  method = "spline()",
  DateTime = datData$DateTime
)

smoothData <- data.frame(
  x = 1:n,
  y = as.vector(smooth(dat$y)),
  method = "smooth()",
  DateTime = datData$DateTime
)

loessData <- data.frame(
  x = 1:n,
  y = predict(loess(y ~ x, dat, span = 0.2)),
  method = "loess()",
  DateTime = datData$DateTime
)

str(loessData)

ggplot(rbind(approxData, splineData, smoothData, loessData), aes(x, y)) + 
  geom_point(dat = dat, aes(x, y), alpha = 0.2, col = "red") +
  geom_line(col = "blue") +
  facet_wrap(~ method) +
  ggtitle("Interpolation and smoothing functions in R") +
  theme_bw(16)

combined <- rbind(approxData, splineData, smoothData, loessData)
str(combined)

ggplot(combined, aes(x = DateTime, y = y)) + 
  scale_x_datetime() +
  geom_point(dat = dat, aes(x = DateTime, y = y), alpha = 0.2, col = "red") +
  geom_line(col = "blue") +
  facet_wrap(~ method) +
  ggtitle("Interpolation and smoothing functions in R") +
  theme_bw(16)

#  new plots since 11/12/15 (delete the old ones to clean up)

ggplot(subset(focus, index > 2375),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle)) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus, index > 2375 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = index)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))


focus2 <- subset(focus, index > 2375)

ggplot(subset(focus2, MS %in% c(4, 5)),  aes(x = lon, y = lat, color = index)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus2, MS %in% c(4, 5)), aes(x = DateTime, y = yield, color = index)) +
  scale_x_datetime() +
  labs(title = paste(plotTitle, "MS = 4 or 5"), x = "Time (tz = Europe/Germany)", y = "plcs") +
  geom_point(size = I(1)) +
  scale_y_continuous() +
  scale_colour_gradientn(colours = matlab.like(64), guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus2, index < 4000 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = index)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus2, index < 2500 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = index)) + 
  geom_point(size = I(1)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20))

ggplot(subset(focus2, index < 2500 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(3)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme_bw()

write.csv(subset(focus2, index < 2500 & MS %in% c(4, 5)), "strip1.csv", row.names = FALSE)

ggplot(subset(focus2, index < 3000 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(3)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme_bw()

ggplot(subset(focus2, index < 3100 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(3)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme_bw()

ggplot(subset(focus2, index < 3120 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(3)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme_bw()

ggplot(subset(focus2, index < 3121 & MS %in% c(4, 5)),  aes(x = lon, y = lat, color = yield)) + 
  geom_point(size = I(3)) +
  labs(title = paste(plotTitle, "MS = 4 or 5")) +
  coord_map() +
  scale_colour_gradientn(colours = matlab.like(64),  
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) +
  theme_bw()

write.csv(subset(focus2, index < 3121 & MS %in% c(4, 5)), "strip2.csv", row.names = FALSE)
