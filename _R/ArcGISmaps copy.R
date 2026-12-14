#Creating GIS maps in R

#Useful libraries
library(R.matlab)
library(maptools)
library(shapefiles)
library(sm)
library(rms)
library(RPyGeo)
library(rgeos)
library(ggmap)
library(gstat)
library(RgoogleMaps)
library(mapproj)
library(raster)
library(rgdal)
library(ggmap)
library(ggplot2)


#Location of MATLAB results workspace
setwd("~/COPBR Matlab scripts/out_tmp")

#Read in .mat file
filename <- "Premier_Unit2_20131114_Filtered_workspace.mat"
data <- readMat(filename)
summary(data)

vtCOPBRLevel3CompositeScore <- data$class.level.03.composite.score[,2]
vtCOPBRLevel2Productivity <- data$class.level.02.prod.res[,2]
vtCOPBRLevel2PowerUtilization <- data$class.level.02.eng.pow.res[,2]
vtCOPBRLevel2FuelEfficiency <- data$class.level.02.fuel.res[,2]
vtCOPBRLevel2Losses <- data$class.level.02.loss.res[,2]
Latitude <- data$in.gps.position.lat[,2]
Longitude <- data$in.gps.position.long[,2]



metrics <- data.frame(vtCOPBRLevel3CompositeScore,vtCOPBRLevel2Productivity,vtCOPBRLevel2PowerUtilization,vtCOPBRLevel2FuelEfficiency,vtCOPBRLevel2Losses,Longitude, Latitude)


##Interpolate Level 3 COmposite Score##
#Need to create a grid of evenly space coordinates
setwd("~/COPBR Matlab scripts/out_tmp")
filelist <- list.files(pattern = "*.csv")

test <- read.csv(filelist[1], sep = ",", header = T)
GPSLong <- test$Longitude
GPSLat <- test$Latitude
Level3CompositeScore <- test$vtCOPBRLevel3CompositeScore

#Remove NA's
GPSLong <- GPSLong[!is.na(GPSLong)]
GPSLat <- GPSLat[!is.na(GPSLat)]
Level3CompositeScore <- Level3CompositeScore[!is.na(Level3CompositeScore)]

minLat <- min(GPSLat)
maxLat <- max(GPSLat)
minLon <- min(GPSLong)
maxLon <- max(GPSLong)

LatThres <- (maxLat - minLat)/99
LatInterval <- seq(minLat, maxLat, LatThres)

LonThres <- (maxLon - minLon)/99
LonInterval <- seq(minLon, maxLon, LonThres)


LonCheck <- NULL
LatCheck <- NULL
for(i in 1:length(LonInterval)){
  LonCheck <- c(LonCheck, rep(LonInterval[i], 100))
  LatCheck <- c(LatCheck, LatInterval)
}

plot(LonCheck, LatCheck, pch = 3)
points(GPSLong, GPSLat, col = 'red')

##the black points threshold area that the red points will be spaced at


newLon <- NULL
newLat <- NULL
#This loop will take a while to run
for(i in 1:length(GPSLong)){
  print(i) #so you can see which number you are on
  for(j in 1:(length(LonCheck)-100)){
    if( GPSLat[i] >= LatCheck[j]
        & GPSLat[i] <= LatCheck[j + 1]
        & GPSLong[i] >= LonCheck[j]
        & GPSLong[i] <= LonCheck[j + 100]
    ){
      newLon <- c(newLon, LonCheck[j])
      newLat <- c(newLat, LatCheck[j])
    }
  }
}

plot(newLon, newLat)

newdf <- cbind(newLon, newLat, Level3CompositeScore)
newdf <- as.data.frame(newdf)
names(newdf) <- c("Lon", "Lat", "Level3CompositeScore")
w <- rep(LonCheck[101] - LonCheck[1], length(newdf$Lon))
newdf$w <- w
newdf$w <- 2*newdf$w
newdf$h <- newdf$w
newdf$w <- 1.5*newdf$w

qplot(Lon, Lat, fill = Level3CompositeScore, data=newdf, geom = "tile", width = w, height=newdf$h)


##Alternate method - faster##
metrics <- data.frame(vtCOPBRLevel3CompositeScore,vtCOPBRLevel2Productivity,vtCOPBRLevel2PowerUtilization,vtCOPBRLevel2FuelEfficiency,vtCOPBRLevel2Losses,Longitude,Latitude)
matrix <- as.matrix(metrics)
colnames(matrix) <- c("Level3CompositeScore","Level2Productivity","Level2PowerUtilization","Level2FuelEfficiency","Level2Losses","Longitude","Latitude")
e <- extent(matrix[,6:7])

r <- raster(e, ncol = 100, nrow = 100)
x <- rasterize(matrix[,6:7], r, matrix[,1], fun = mean)
plot(x)

#For files without Level 2 Losses
metrics <- data.frame(vtCOPBRLevel3CompositeScore,vtCOPBRLevel2Productivity,vtCOPBRLevel2PowerUtilization,vtCOPBRLevel2FuelEfficiency,Longitude,Latitude)
matrix <- as.matrix(metrics)
e <- extent(matrix[,5:6])
r <- raster(e, ncol = 100, nrow = 100)
x <- rasterize(matrix[,5:6], r, matrix[,1], fun = mean)
plot(x)


###Use ggmap/ggplot2 for metrics###
#First create a plot of the combine path

#filename <- "Premier_Unit2_20131114_Filtered_workspace.mat
#data <-readMat(filename)
#vtCOPBRLevel3CompositeScore <- data$class.level.03.composite.score[,2]
#vtCOPBRLevel2Productivity <- data$class.level.02.prod.res[,2]
#vtCOPBRLevel2PowerUtilization <- data$class.level.02.eng.pow.res[,2]
#vtCOPBRLevel2FuelEfficiency <- data$class.level.02.fuel.res[,2]
#vtCOPBRLevel2Losses <- data$class.level.02.loss.res[,2]
#Latitude <- data$in.gps.position.lat[,2]
#Longitude <- data$in.gps.position.long[,2]

lo <- Longitude
la <- Latitude


lo <- lo[!is.na(lo)] #Remove NA values
la <- la[!is.na(la)] #Remove NA values
lo <- lo[lo != 0]
la <- la[la != 0]
 
lon = c(min(lo), max(lo))
lat = c(min(la), max(la))

field <- cbind(lo, la)
field <- as.data.frame(field)


Map = qbbox(lat,lon)
z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
Overall_Map = get_map(location = c(left = min(lo), bottom = min(la), right = max(lo), top = max(la)), zoom = z, source = 'google', maptype = "satellite")
Overall_Map = ggmap(Overall_Map)

n_map = Overall_Map + geom_point(data=field, aes(x=lo, y = la, colour = "red"), size = I(1))
p <- n_map + labs(title = filename, x = "Longitude", y = "Latitude")



##Plot combine path, colorized by Level 3 Composite Score##

#filename <- "Premier_Unit2_20131114_Filtered_workspace.mat
#data <-readMat(filename)
#vtCOPBRLevel3CompositeScore <- data$class.level.03.composite.score[,2]
#vtCOPBRLevel2Productivity <- data$class.level.02.prod.res[,2]
#vtCOPBRLevel2PowerUtilization <- data$class.level.02.eng.pow.res[,2]
#vtCOPBRLevel2FuelEfficiency <- data$class.level.02.fuel.res[,2]
#vtCOPBRLevel2Losses <- data$class.level.02.loss.res[,2]
#Latitude <- data$in.gps.position.lat[,2]
#Longitude <- data$in.gps.position.long[,2]

lo <- Longitude
la <- Latitude

lo <- lo[!is.na(lo)] #Remove NA values
la <- la[!is.na(la)] #Remove NA values
lo <- lo[lo != 0]
la <- la[la != 0]

lon = c(min(lo), max(lo))
lat = c(min(la), max(la))

field <- cbind(lo, la, vtCOPBRLevel3CompositeScore)
field <- as.data.frame(field)


Map = qbbox(lat,lon)
z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
Overall_Map = get_map(location = c(left = min(lo), bottom = min(la), right = max(lo), top = max(la)), zoom = z, source = 'google', maptype = "satellite")
Overall_Map = ggmap(Overall_Map)

n_map = Overall_Map + geom_point(data=field, aes(x=lo, y = la, colour = factor(vtCOPBRLevel3CompositeScore)), size = I(1/4))
n_map = n_map + scale_colour_gradient(limits = c(0,100), low = "red", high = "blue")
name <- filename
p <- n_map + labs(title = title, x = "Longitude", y = "Latitude")

png(paste(filename, ".png", sep = ""), width = 1024, height = 768)
dev.off()




##Alert PLots##

alert1 <- data$alert.01.low.speed.yield.res[,2]
alert2 <- data$alert.02.unload.prod.drop.res[,2]
alert3 <- data$alert.03.concave.tight.res[,2]
alert4 <- data$alert.04.field.trans.res[,2]
alert5 <- data$alert.05.uphill.unload.res[,2]
alert6 <- data$alert.06.low.cut.res[,2]


#Remove NA's
alert1 <- alert1[!is.na(alert1)] 
alert2 <- alert2[!is.na(alert2)]
alert3 <- alert3[!is.na(alert3)]
alert4 <- alert4[!is.na(alert4)]
alert5 <- alert5[!is.na(alert5)]
alert6 <- alert6[!is.na(alert6)]

index <- 1:length(data$alert.01.low.speed.yield.res)

alerts <- cbind(data$alert.01.low.speed.yield.res[,2], data$alert.02.unload.prod.drop.res[,2], data$alert.03.concave.tight.res[,2], data$alert.04.field.trans.res[,2], data$alert.05.uphill.unload.res[,2], data$alert.06.low.cut.res[,2], Longitude, Latitude)

alertnumber <- rep(NA, length(alerts[,1]))
for(i in 1:length(alerts[,1])){
  for(j in 1:6){ #number of alerts
    if(alerts[i,j] > 0){
      alertnumber[i] <- j
    }
  }
}

metrics <- data.frame(Longitude,Latitude)

data$alerts <- alertnumber


lon = c(min(Longitude), max(Longitude))
lat = c(min(Latitude), max(Latitude))

Map = qbbox(lat,lon)
z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
Overall_Map = get_map(location = c(left = min(Longitude), bottom = min(Latitude), right = max(Longitude), top = max(Latitude)), zoom = z, source = 'google', maptype = "satellite")
Overall_Map = ggmap(Overall_Map)

n_map = Overall_Map + geom_point(data=metrics, aes(x=Longitude, y = Latitude, colour = factor(alertnumber)), size = I(1/4))
n_map = n_map + scale_color_manual(values=c("1"="red", "2"="blue", "3" = "green", "4"="yellow", "5"="purple", "6"="orange"), guide = guide_legend(title = "Alerts (1-6)"))
title <- paste("Premier_Unit2_20131114_Filtered")
p <- n_map + labs(title = title, x = "Longitude", y = "Latitude")


##Plot only initial alert trigger##
library(R.matlab)
setwd("C:\\Users\\lh82569\\Documents\\COPBR\\")
filename <- "Premier_Unit2_20131114_Filtered_workspace.mat"
data <- readMat(filename)
summary(data)

#Longitude <- data$in.gps.position.long[,2]
#Latitude <- data$in.gps.position.lat[,2]

test <- data

alerts <- cbind(test$alert.triggered.list[,1], test$alert.triggered.list[,2], test$alert.triggered.list[,3],  
                test$alert.triggered.list[,4], test$alert.triggered.list[,5], test$alert.triggered.list[,6])

AlertMatrix <- matrix(NA, nrow(alerts), 12)
Coords <- cbind(test$in.gps.position.long[,2], test$in.gps.position.lat[,2])
#Alert Matrix will store the Lon/Lat values of when the alerts were first triggered
#6 alerts * 2 coordinates = 12 columns
#the first 6 columns will the the longitude of the 6 alerts
#the last 6 columns will be the latitude of the 6 alerts

#save the name of all the alerts in the alerts matrix
#use the flag alert columns
  

for(i in 1:(nrow(alerts)-1)){ #this loop iterates through all the points in the loop
  for(j in 1:6){ #this loop iterates through the alerts
    if(alerts[i+1,j] == 1 & alerts[i,j]==0){
      AlertMatrix[i,j] <- Coords[i,1]
      AlertMatrix[i,j+6] <- Coords[i,2]
    }
  }
}

#There are going to be a lot of NA values in the AlertMatrix
alert1 <- cbind(AlertMatrix[,1], AlertMatrix[,7])
#so alert1 has the Lon/Lat for the first alert
alert1 <- alert1[!is.na(alert1[,1]), ]

alert2 <- cbind(AlertMatrix[,2], AlertMatrix[,8])
alert2 <- alert2[!is.na(alert2[,1]), ]

alert3 <- cbind(AlertMatrix[,3], AlertMatrix[,9])
alert3 <- alert3[!is.na(alert3[,1]), ]

alert4 <- cbind(AlertMatrix[,4], AlertMatrix[,10])
alert4 <- alert4[!is.na(alert4[,1]), ]

alert5 <- cbind(AlertMatrix[,5], AlertMatrix[,11])
alert5 <- alert5[!is.na(alert5[,1]), ]

alert6 <- cbind(AlertMatrix[,6], AlertMatrix[,12])
alert6 <- alert6[!is.na(alert6[,1]), ]


rank <- rep(1,17)
rank <- c(rank, rep(3,4))
rank <- c(rank, rep(5,4))
rank

lon <- c(alert1[,1], alert3[,1], alert5[,1])
lat <- c(alert1[,2], alert3[,2], alert5[,2])
alerts <- data.frame(lon,lat,rank)


Map = qbbox(lat,lon)
z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
Overall_Map = get_map(location = c(left = min(Longitude), bottom = min(Latitude), right = max(Longitude), top = max(Latitude)), zoom = z, source = 'google', maptype = "satellite")
Overall_Map = ggmap(Overall_Map)

n_map = Overall_Map + geom_point(data=alerts, aes(x=lon, y = lat, colour = factor(rank)))
n_map = n_map + scale_color_manual(values=c("1"="red", "3" = "green", "5"="purple"), guide = guide_legend(title = "Alerts (1-6)"))
title <- paste("Premier_Unit2_20131114_Filtered_alertplot")
p <- n_map + labs(title = title, x = "Longitude", y = "Latitude")



