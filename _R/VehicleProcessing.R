PlotTitle <- "K9770S7456 20120601-20121003" # plot title - update on each run
OutFileName <- "K9770S7456" # output file name - update on each run
MTG1 <- read.csv("MTG789899_20120918.csv") # 1st MTG file - update on each run
MTG2 <- read.csv("MTG789899_20121003.csv") # 2nd MTG file - update on each run
SpeedIncrement <- 5 # for plots using Speed as a color code (either 1 MPH or 5 MPH)
ShapeFileDim <- "KastensShapes.csv" # shape file dimensions

library(ggplot2) # required for plot routines
library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging
library(maps) # required for correct Lon/Lat projections for ggplot2 coord_map()

# fix missmatches in variable naming between MTGs:  MG_Latitude/MG_Longitude vs. Latitude/Longitude
names(MTG1)
MTG1 <- within(MTG1, {
  MG_Latitude <- Latitude
  rm(Latitude)
  MG_Longitude <- Longitude
  rm(Longitude)
  }
)

names(MTG2)
MTG2 <- MTG2[ , names(MTG1)]
VehicleData <- rbind(MTG1, MTG2)
rm(MTG1)
rm(MTG2)

VehicleData$RndSpeed <- as.factor(SpeedIncrement*round(VehicleData$GroundSpeed/SpeedIncrement))

# Plot overall path to check
png(paste("VehicleData.png", sep=""))
qplot(MG_Longitude, MG_Latitude, geom="point", color=RndSpeed, size=I(1/5), data=VehicleData) + 
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') +  
  coord_map()
dev.off()

# need to add 'coord_map()' to all Lon/Lat maps

plot.MTG.Date <- function(MTGdata) {
  Date <- sort(unique(MTGdata$fileDate))
  for (i in 1:length(Date)) {
    PlotData <- MTGdata[MTGdata$fileDate == Date[i], ]
    if(sum(complete.cases(PlotData$MG_Longitude, PlotData$MG_Latitude)) != 0) {
      png(paste("PlotByDate", Date[i], ".png", sep=""))
      print(qplot(MG_Longitude, MG_Latitude, geom="point", color=RndSpeed, size=I(1/5), data=PlotData) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste(PlotTitle, "on", Date[i]))
      )
      dev.off()
    }
  }
}

plot.MTG.Date(VehicleData)

FieldData <- read.csv(ShapeFileDim) # Field data frame
FieldData$Notes <- as.character(FieldData$Notes)

VehicleData$InField <- rep(0, length(VehicleData$fileDate)) # assume not in a field
VehicleData$InField <- as.integer(VehicleData$InField) # make sure integer, not logical

for(i in 1:dim(FieldData)[1]) {
  VehicleData$InField[with(VehicleData, FieldData$x1[i] <= MG_Longitude & MG_Longitude <= FieldData$x2[i] & FieldData$y1[i] <= MG_Latitude & MG_Latitude <= FieldData$y2[i])] <- FieldData$Field[i]
}

SpeedIncrement <- 1 # 1 mph increments
VehicleData$RndSpeed <- as.factor(SpeedIncrement*round(VehicleData$GroundSpeed/SpeedIncrement))

# Plot paths in each field
plot.MTG.Field <- function(FieldDF, MTGdata) {
  Field <- c(0, FieldDF$Field)
  FName <- c("", FieldDF$Notes)
  for (i in 1:length(Field)) {
    PlotData <- MTGdata[MTGdata$InField == Field[i], ]
    if(sum(complete.cases(PlotData$MG_Longitude, PlotData$MG_Latitude)) != 0) {
      png(paste("PlotByField-", Field[i], ".png", sep=""))
      print(qplot(MG_Longitude, MG_Latitude, geom="point", color=RndSpeed, data=PlotData, size=I(1)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste(PlotTitle, "in Field", Field[i], FName[i]))
      )
      dev.off()
    }
  }
}

plot.MTG.Field(FieldData, VehicleData)

VehicleData$Secs <- with(VehicleData, 1)
VehicleData$Mins <- with(VehicleData, Secs/60)
VehicleData$Hours <- with(VehicleData, Mins/60)
VehicleData$Miles <- with(VehicleData, Hours*GroundSpeed)

VehicleData$TranHr <- with(VehicleData, ifelse(InField == 0, Hours, 0)) # not in field - transport
VehicleData$FieldHr <- with(VehicleData, ifelse(InField >= 1, Hours, 0)) # in field - working
VehicleData$TranMi <- with(VehicleData, ifelse(InField == 0, Miles, 0)) # not in field - transport
VehicleData$FieldMi <- with(VehicleData, ifelse(InField >= 1, Miles, 0)) # in field - working

SumTable <- aggregate(VehicleData[c("FieldHr", "FieldMi",
                              "TranHr", "TranMi",
                              "Hours", "Miles")], 
                      by = VehicleData[c("fileDate")],
                      FUN=sum, na.rm=TRUE)

write.csv(SumTable, paste(OutFileName, "byfileDate.csv", sep=""))

SumTable <- aggregate(VehicleData[c("FieldHr", "FieldMi",
                              "TranHr", "TranMi",
                              "Hours", "Miles")], 
                      by = VehicleData[c("InField")],
                      FUN=sum, na.rm=TRUE)

write.csv(SumTable, paste(OutFileName, "byField.csv", sep=""))

rm(list = ls()) # optional - remove objects to save space