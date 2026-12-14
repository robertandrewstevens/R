# Analyze PS6807461

#setwd("C:\\Data\\PGMPKUP03403")
#list.files(pattern = "*.csv")

FileName <- "C:\\Data\\PS6807461\\PS6807461_20121026_085432.csv"
ShapeFileDim <- "PGFShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)
#OutFileName <- "MTG789899_20121003.csv" # output file name - update on each run

library(ggplot2) # required for plot routines
library(maps) # required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging (not used now)
library(grid) # for arrows (use later?)
library(gridExtra) # for text boxes
library(rpart)

readPlotMtgFile <- function(filename, fieldData) {
  # read CAN data in csv file format
  # read the header on line 1
  filehead <- read.csv(filename, header=F, nrows=1, as.is = TRUE)

  # read in the data starting on line 3
  filedata <- read.csv(filename, header=F, skip=2)

  # assign variable names and file ID, Date and Time
  filehead <- make.unique(as.character(filehead)) # make sure variable names are unique
  names(filedata) <- filehead
  colnames(filedata) <- gsub(" ", "_", colnames(filedata)) # take out any spaces in the variable names
  
  # fix missspelling in GPS_Altitude, and rename MG_Longitude to Longitude and MG_Latitude to Latitude
  filedata <- within(filedata, {
    if(!is.null(filedata$GPS_Altitiude)) {
      GPS_Altitude <- GPS_Altitiude
      rm(GPS_Altitiude)
    }
    if(!is.null(filedata$MG_Latitude)) { 
      Latitude <- MG_Latitude
      rm(MG_Latitude)
    }
    if(!is.null(filedata$MG_Longitude)) {  
      Longitude <- MG_Longitude
      rm(MG_Longitude)
    }
  })
  
  filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
  filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
  
  for(i in 1:dim(fieldData)[1]) {
    filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
  }
  
  filedata
}

MtgData <- readPlotMtgFile(FileName, fieldData)

str(MtgData)

Field84 <- MtgData[MtgData$InField ==84,]


plotMtgVarMap <- function(MTGdata, PlotTitle) {
  for (i in 2:length(MTGdata)) {
    if(sum(complete.cases(MTGdata[ , i])) != 0) {
      png(paste(PlotTitle, "-", names(MTGdata)[i], ".png", sep=""))
      print(qplot(Longitude, Latitude, geom="point", color=MTGdata[,i], size=I(2), data=MTGdata) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') + 
        coord_map() +
        opts(title = paste(PlotTitle)) +
        scale_colour_gradientn(colours = rainbow(7)) +
        labs(colour = names(MTGdata)[i])
      )
      dev.off()
    }
  }
}

dim(Field84)
length(Field84)
names(Field84)[2]

plotMtgVarMap(Field84, "PGF PS6807461_20121026_085432 Field 84")

png(paste("PGF PS6807461_20121026_085432 Field 84", "-", "CAN_EngineSpeed", ".png", sep=""))
print(qplot(Longitude, Latitude, geom="point", color=CAN_EngineSpeed, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  opts(title = paste("PGF PS6807461_20121026_085432 Field 84")) +
  scale_colour_gradientn(colours = rainbow(7))
)
dev.off()



Field84$ESpeed1500 <- with(Field84, ifelse(CAN_EngineSpeed < 1500, 0, 1))
table(Field84$ESpeed1500)
Field84$GSpeed1 <- with(Field84, ifelse(GroundSpeed <= 1, 0, 1))
table(Field84$GSpeed1)
with(Field84, table(ESpeed1500, GSpeed1))

str(Field84)

table(Field84$CAN_Header_Position_Percent)
table(Field84$CAN_SeparatorEngage)
table(Field84$CAN_UnloadingAugerPstn)
#table(Field84$CAN_Unloading_Auger_Drive_Engaged)
table(Field84$MachineHarvestingStatus)
with(Field84, table(CAN_SeparatorEngage, MachineHarvestingStatus))

qplot(CAN_Header_Position_Percent, data = Field84, binwidth = 1)
qplot(CAN_Header_Position_Percent, data = Field84, binwidth = 1, fill=as.factor(MachineHarvestingStatus))

qplot(CAN_UnloadingAugerPstn, data = Field84, binwidth = 1)
qplot(CAN_UnloadingAugerPstn, data = Field84, binwidth = 1, fill=as.factor(MachineHarvestingStatus))

qplot(CAN_Feederhouse_Height, data = Field84, binwidth = 1)
qplot(CAN_Feederhouse_Height, data = Field84, binwidth = 1, fill=as.factor(MachineHarvestingStatus))
qplot(CAN_Feederhouse_Height, data = Field84, binwidth = 10)
qplot(CAN_Feederhouse_Height, data = Field84, binwidth = 10, fill=as.factor(MachineHarvestingStatus))

set.seed(123)
Field84.rp <- rpart(MachineHarvestingStatus ~ ., data=Field84, cp=1e-4)
plotcp(Field84.rp)
Field84.rpp <- prune(Field84.rp, cp=0.0041)
Field84.rpp
plot(Field84.rpp)
text(Field84.rpp, cex=0.5)



plotMtgPath <- function(MTGdata, PlotTitle) {
  # Plot overall path to check
  
  if(sum(complete.cases(MTGdata$Longitude, MTGdata$Latitude)) != 0) {
    png(paste(ProjectTitle, "-", PlotTitle, ".png", sep=""), width=1024, height=768)
    p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, size=I(2), data=MTGdata) +
      scale_x_continuous('Longitude') + 
      scale_y_continuous('Latitude') + 
      coord_map() +
      opts(title = paste(ProjectTitle, PlotTitle)) +
      scale_colour_gradientn(colours = rainbow(7))
    g <- tableGrob(plotTable(MTGdata))
    grid.arrange(p, g, nrow=1, widths=c(4.5,1))
    dev.off()
  }
}





set.seed(123)
Field84.rp <- rpart(CAN_FuelRate ~ ., data=Field84, cp=1e-3)
plotcp(Field84.rp)
Field84.rpp <- prune(Field84.rp, cp=0.0018)
Field84.rpp

#pngf("Tree.png", width=1024, height=768)
#svg("Tree.svg")
pdf("Tree.pdf", width=10, height=8)
plot(Field84.rpp)
text(Field84.rpp, cex=0.5)
dev.off()

names(Field84)
str(Field84)

qplot(NavigationBasedVehicleSpeed, GroundSpeed, data=Field84, geom=c("point", "smooth"), asp=1)
cor(Field84$NavigationBasedVehicleSpeed, Field84$GroundSpeed)

qplot(CompassBearing, Heading, data=Field84, geom=c("point", "smooth"), asp=1)
cor(Field84$CompassBearing, Field84$Heading)

qplot(Altititude, GPS_Altitude, data=Field84, geom=c("point", "smooth"), asp=1)
cor(Field84$Altititude, Field84$GPS_Altitude)

qplot(NavigationBasedVehicleSpeed, CAN_FuelRate, data=Field84, geom=c("point", "smooth"), asp=1)
qplot(GroundSpeed, CAN_FuelRate, data=Field84, geom=c("point", "smooth"), asp=1)
qplot(CAN_EngineSpeed, CAN_FuelRate, data=Field84, geom=c("point", "smooth"), asp=1)
qplot(CAN_Feederhouse_Height, CAN_FuelRate, data=Field84, geom=c("point", "smooth"), asp=1)
qplot(CAN_SeparatorEngage, CAN_FuelRate, data=Field84, geom=c("point", "smooth"), asp=1)

library(akima)

im <- with(Field84,interp(CAN_EngineSpeed, CAN_Feederhouse_Height, CAN_FuelRate, duplicate="mean"))
with(im, image(x,y,z, xlab="Engine Speed", ylab="Feederhouse Height", main="Fuel Rate"))
with(im, contour(x,y,z, xlab="Engine Speed", ylab="Feederhouse Height", main="Fuel Rate"))

im <- with(Field84,interp(Longitude, Latitude,  GPS_Altitude, duplicate="mean"))
with(im, image(x,y,z, xlab="Longitude", ylab="Latitude", main="GPS_Altitude"))
with(im, contour(x,y,z, xlab="Longitude", ylab="Latitude",main="GPS_Altitude"))

im <- with(Field84,interp(Longitude, Latitude,Altititude, duplicate="mean"))
with(im, image(x,y,z, xlab="Longitude", ylab="Latitude", main="Altititude"))
with(im, contour(x,y,z, xlab="Longitude", ylab="Latitude",main="Altititude"))

summary(lm(CAN_FuelRate ~ NavigationBasedVehicleSpeed*CAN_EngineSpeed* CAN_Feederhouse_Height, data=Field84), corr=F)
summary(lm(CAN_FuelRate ~ GroundSpeed*CAN_EngineSpeed* CAN_Feederhouse_Height, data=Field84), corr=F)
summary(lm(CAN_FuelRate ~ CAN_SeparatorEngage*GroundSpeed*CAN_EngineSpeed* CAN_Feederhouse_Height, data=Field84), corr=F)

summary(lm( CAN_FuelRate ~ GroundSpeed*
                           CAN_EngineSpeed*
                           CAN_Feederhouse_Height*
                           CAN_SeparatorEngage*
                           Harvest_Mass_Flow_Rate*
                           Heading*
                           Pitch*
                           CAN_UnloadingAugerPstn*
                           CAN_Header_Position_Percent, data=Field84), corr=F)

Field84.lm <- step(lm( CAN_FuelRate ~ GroundSpeed*
  CAN_EngineSpeed*
  CAN_Feederhouse_Height*
  CAN_SeparatorEngage*
  Harvest_Mass_Flow_Rate*
  Heading*
  Pitch*
  CAN_UnloadingAugerPstn*
  CAN_Header_Position_Percent, data=Field84), direction="both")

summary(Field84.lm, corr=F)

qplot(Sample, GroundSpeed, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, CAN_EngineSpeed, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, CAN_Feederhouse_Height, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, CAN_FuelRate, geom=c("point", "line"), color=CAN_SeparatorEngage, data=Field84)
qplot(Sample, Harvest_Mass_Flow_Rate, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, Heading, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, Pitch, geom=c("point", "line"), color=CAN_FuelRate, data=Field84) +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Sample, CAN_FuelRate, geom=c("point", "line"), color=CAN_UnloadingAugerPstn, data=Field84)
qplot(Sample, CAN_FuelRate, geom=c("point", "line"), color=CAN_Header_Position_Percent, data=Field84)

qplot(Longitude, Latitude, geom="point", color=GroundSpeed, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_FuelRate, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_EngineSpeed, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_Feederhouse_Height, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_SeparatorEngage, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=Harvest_Mass_Flow_Rate, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=Heading, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=Pitch, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_UnloadingAugerPstn, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))
qplot(Longitude, Latitude, geom="point", color=CAN_Header_Position_Percent, size=I(2), data=Field84) +
  scale_x_continuous('Longitude') + 
  scale_y_continuous('Latitude') + 
  coord_map() +
  scale_colour_gradientn(colours = rainbow(7))



#demo(image)
image(x = Field84$CAN_EngineSpeed, 
      y = Field84$CAN_Feederhouse_Height, 
      z = maxtrix(Field84$CAN_FuelRate, length(unique(Field84$CAN_EngineSpeed)), length(unique(Field84$CAN_Feederhouse_Height))))
      #demo(persp)
persp(Field84$CAN_EngineSpeed, Field84$CAN_Feederhouse_Height, Field84$CAN_FuelRate)
contour(Field84$CAN_EngineSpeed, Field84$CAN_Feederhouse_Height, Field84$CAN_FuelRate)




# code to plot each individual GPS/CAN channel
plotMtgVar <- function(MTGdata, PlotTitle) {
  for (i in 2:length(MTGdata)) {
    if(sum(complete.cases(MTGdata[ , i])) != 0) {
      png(paste(ProjectTitle, "-", PlotTitle, "-var-", i, ".png", sep=""), width=1024, height=768)
      plot(MTGdata[ , i], ylab=names(MTGdata[i]), main=paste(ProjectTitle, PlotTitle), type="o", pch=20)
      dev.off()
    }
  }
}

plotTable <- function(PlotData) {
  # Plot table to add to Longitude/Latitude plots

  # for later - if we create a distance formula
  #x.min <- min(PlotData$Longitude)
  #x.max <- max(PlotData$Longitude)
  #y.min <- min(PlotData$Latitude)
  #y.max <- max(PlotData$Latitude)
  
  Metric <- c("FieldHr", "FieldMi", "TranHr", "TranMi", "Hours", "Miles")
  
  PlotData <- within(PlotData, {    
    Secs    <- 1
    Mins    <- Secs/60
    Hours   <- Mins/60
    Miles   <- Hours*GroundSpeed
    TranHr  <- ifelse(InField == 0, Hours, 0) # not in field - transport
    FieldHr <- ifelse(InField >= 1, Hours, 0) # in field - working
    TranMi  <- ifelse(InField == 0, Miles, 0) # not in field - transport
    FieldMi <- ifelse(InField >= 1, Miles, 0) # in field - working
  })
  
  SumFieldHr <- round(sum(PlotData$FieldHr, na.rm=TRUE), 1)
  SumFieldMi <- round(sum(PlotData$FieldMi, na.rm=TRUE), 0)
  SumTranHr  <- round(sum(PlotData$TranHr , na.rm=TRUE), 1)
  SumTranMi  <- round(sum(PlotData$TranMi , na.rm=TRUE), 0)
  SumHours   <- round(sum(PlotData$Hours  , na.rm=TRUE), 1)
  SumMiles   <- round(sum(PlotData$Miles  , na.rm=TRUE), 0)
  
  Value <- c(SumFieldHr, SumFieldMi, SumTranHr, SumTranMi, SumHours, SumMiles)
  
  labs <- cbind(Metric, Value)
}

plotMtgPath <- function(MTGdata, PlotTitle) {
  # Plot overall path to check
  
  if(sum(complete.cases(MTGdata$Longitude, MTGdata$Latitude)) != 0) {
    png(paste(ProjectTitle, "-", PlotTitle, ".png", sep=""), width=1024, height=768)
    p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, size=I(2), data=MTGdata) +
      scale_x_continuous('Longitude') + 
      scale_y_continuous('Latitude') + 
      coord_map() +
      opts(title = paste(ProjectTitle, PlotTitle)) +
      scale_colour_gradientn(colours = rainbow(7))
    g <- tableGrob(plotTable(MTGdata))
    grid.arrange(p, g, nrow=1, widths=c(4.5,1))
    dev.off()
  }
}

# Plot paths in each field
plotMtgField <- function(FieldDF, MTGdata, PlotTitle) {
  
  Field <- c(0, FieldDF$Field)
  FName <- c("", FieldDF$Notes)
  
  for (i in 1:length(Field)) {
    PlotData <- MTGdata[MTGdata$InField == Field[i], ]
    if(sum(complete.cases(PlotData$Longitude, PlotData$Latitude)) != 0) {
      png(paste(ProjectTitle, "-", PlotTitle, "-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, data=PlotData, size=I(2)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste(ProjectTitle, PlotTitle, "\n", "Field", Field[i], FName[i])) +
        scale_colour_gradientn(colours = rainbow(7)) 
      labs <- plotTable(PlotData)
      g <- tableGrob(labs)
      grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      dev.off()
    
      # save results for table
      rptData <- data.frame(filename = PlotTitle,
                            field    = Field[i],
                            FieldHr  = labs[1, 2],
                            FieldMi  = labs[2, 2],
                            TranHr   = labs[3, 2],
                            TranMi   = labs[4, 2],
                            Hours    = labs[5, 2],
                            Miles    = labs[6, 2])

      rptFile <- paste(ProjectTitle, ".csv", sep="")
     
      if (!file.exists(rptFile)) { # if file does not exist, create file with header
        write.table(rptData, rptFile, sep=",", row.names = FALSE)
      }
      else { # otherwise append without header
        write.table(rptData, rptFile, sep=",", row.names = FALSE, append=TRUE, col.names=FALSE)
      }
    }
  }
}


readMtg <- function (fieldData) 
{
  # read MTG csv files in a directory
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    fileData = readPlotMtgFile(filelist[i], fieldData)
  }
}



# end of script - "leftover" code follows

# need to save file with fixed names (MG_Latitude, MG_Longitude, Altitiude)
# also create a data dictionary - for the variables found in the data set
# and generate a summary report for # records, time, distance, in field vs. out-of-field
# save report and merge with other vehicles


names(MTGfile) # just to check the variable names
str(MTGfile) # just to check data structure
MTGfile <- arrange(MTGfile, fileDate, fileTime, Sample) # just to make sure they are in the right order

# code to plot each individual GPS/CAN channel
plot.MTG.var <- function(MTGdata) {
  for (i in 1:length(MTGdata)) {
    if(sum(complete.cases(MTGdata[ , i])) != 0) {
      png(paste("plot-", i, ".png", sep=""))
      plot(MTGdata[ , i], ylab=names(MTGdata[i]), main=PlotTitle)
      dev.off()
    }
  }
}

# remove fileID so it finishes (doesn't crash) and store in temporary datafram
MTGfile_temp <- within(MTGfile, rm(fileID))
plot.MTG.var(MTGfile_temp) # plot each individual GPS/CAN channel
rm(MTGfile_temp) # remove temporary dataframe

# code to locate bad values - automate data checking?
(maxGroundSpeed <- max(MTGfile$GroundSpeed, na.rm=T))
(minGroundSpeed <- min(MTGfile$GroundSpeed, na.rm=T))
(maxLatitude <- max(MTGfile$Latitude, na.rm=T))
(minLatitude <- min(MTGfile$Latitude, na.rm=T))
(maxLongitude <- max(MTGfile$Longitude, na.rm=T))
(minLongitude <- min(MTGfile$Longitude, na.rm=T))
(maxAltitude <- max(MTGfile$GPS_Altitude, na.rm=T))
(minAltitude <- min(MTGfile$GPS_Altitude, na.rm=T))

# combine fileDate and fileTime
MTGfile$fileDateTime <- paste(MTGfile$fileDate, MTGfile$fileTime)

# print file Dates and Times where max and min values occurr
table(MTGfile$fileDateTime[MTGfile$GroundSpeed == maxGroundSpeed])
table(MTGfile$fileDateTime[MTGfile$GroundSpeed == minGroundSpeed])
table(MTGfile$fileDateTime[MTGfile$Latitude == maxLatitude])
table(MTGfile$fileDateTime[MTGfile$Latitude == minLatitude])
table(MTGfile$fileDateTime[MTGfile$Longitude == maxLongitude])
table(MTGfile$fileDateTime[MTGfile$Longitude == minLongitude])
table(MTGfile$fileDateTime[MTGfile$GPS_Altitude == maxAltitude])
table(MTGfile$fileDateTime[MTGfile$GPS_Altitude == minAltitude])

# at this point, manually remove bad values from source CSV file and start over.
# Bad values tend to be adjacent values in the same row or continue for multiple rows,
# so you can find more bad values by just looking.
# Might find a way to do this internal to R and avoid having to re-read the data.

reportMtg <-function(MtgData, FileNum) {
  # generate report and save in file (csv or text?)
  
  # use 'within' function?
  MtgData$Secs <- with(MtgData, 1)
  MtgData$Mins <- with(MtgData, Secs/60)
  MtgData$Hours <- with(MtgData, Mins/60)
  MtgData$Miles <- with(MtgData, Hours*GroundSpeed)
  
  MtgData$TranHr <- with(MtgData, ifelse(InField == 0, Hours, 0)) # not in field - transport
  MtgData$FieldHr <- with(MtgData, ifelse(InField >= 1, Hours, 0)) # in field - working
  MtgData$TranMi <- with(MtgData, ifelse(InField == 0, Miles, 0)) # not in field - transport
  MtgData$FieldMi <- with(MtgData, ifelse(InField >= 1, Miles, 0)) # in field - working
  
  SumTable <- aggregate(MtgData[c("FieldHr", "FieldMi", "TranHr", "TranMi", "Hours", "Miles")], 
                        # by = MtgData[c("fileDate", "InField")],
                        by = MtgData[c("InField")],
                        FUN=sum, na.rm=TRUE)
  
}

write.csv(MTGfile, OutFileName)

rm(list = ls()) # optional - remove objects to save space
