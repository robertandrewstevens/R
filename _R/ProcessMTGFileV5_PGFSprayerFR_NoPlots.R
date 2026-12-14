# Process individual MTG files in a directory

setwd("C:\\Data\\KFRSEMI13154B") # (don't need this version for this MTG directory!)
list.files(pattern = "*.csv")

ProjectTitle <- "KFRSEMI13154B" # plot title - update on each run 
ShapeFileDim <- "KastensShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)
#OutFileName <- "MTG789899_20121003.csv" # output file name - update on each run

readMtg(fieldData) # call function 'readMtg' which calls function 'readPlotMtgFile' for each csv file


library(ggplot2) # required for plot routines
library(maps) # required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging (not used now)
library(grid) # for arrows (use later?)
library(gridExtra) # for text boxes

titleSlide <- function() {
  # create a plot with just the file header information
  png(paste(ProjectTitle, ".png", sep=""), width=1024, height=768)
  plot(c(0,0,1,1), c(0,1,0,1), xlab="", ylab="", xaxt="n", yaxt ="n", type="n")
  text(0.5, 0.5, ProjectTitle, cex=5)
  dev.off()
}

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
    #if(!is.null(filedata$Lat)) { # on Premier Sprayer
    #  Latitude <- Lat
    #  Latitude <- -210 + Latitude/10^7
    #  rm(Lat)
    #}
    #if(!is.null(filedata$Lon)) {  # on Premier Sprayer
    #  Longitude <- Lon
    #  Longitude <- -210 + Longitude/10^7
    #  rm(Lon)
    #}
  })
  
  filename <- gsub(".csv", "", filename) # remove ".csv" from file names
  
  #titleSlide()
  
  #plotMtgVar(filedata, filename) # plot each individual GPS/CAN channel
  
  filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
  filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
  
  for(i in 1:dim(fieldData)[1]) {
    filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
  }
  
  #plotMtgPath(filedata, filename) # plot path

  plotMtgField(fieldData, filedata, filename) # plot data in a field
  
  filedata
}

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
  
  Metric <- c("FieldHr", "FieldMi", "FieldGal", "TransHr", "TransMi", "TransGal", "TotalHr", "TotalMi", "TotalGal")
  
  PlotData <- within(PlotData, {    
    Secs    <- 1
    Mins    <- Secs/60
    Hours   <- Mins/60
    Miles   <- Hours*GroundSpeed
    TranHr  <- ifelse(InField == 0, Hours, 0) # not in field - transport
    FieldHr <- ifelse(InField >= 1, Hours, 0) # in field - working
    TranMi  <- ifelse(InField == 0, Miles, 0) # not in field - transport
    FieldMi <- ifelse(InField >= 1, Miles, 0) # in field - working
    # Fuel Use (Liters/Hour)
    Gallons <- 0
    
    if(!is.null(PlotData$FuelRate)) { 
      Gallons <- FuelRate/(3.78541*60*60) # 1 Gal = 3.78541L, convert hours to seconds
    }
    if(!is.null(PlotData$CAN_FuelRate)) { 
      Gallons <- CAN_FuelRate/(3.78541*60*60) # 1 Gal = 3.78541L, convert hours to seconds
      # Kastens Sprayer in gal/hr!!!
      # Gallons <- CAN_FuelRate/(60*60) # convert hours to seconds
    }
    
    TranGal  <- ifelse(InField == 0, Gallons, 0) # not in field - transport
    FieldGal <- ifelse(InField >= 1, Gallons, 0) # in field - working
  })
  
  SumFieldHr  <- round(sum(PlotData$FieldHr , na.rm=TRUE), 2)
  SumFieldMi  <- round(sum(PlotData$FieldMi , na.rm=TRUE), 2)
  SumTranHr   <- round(sum(PlotData$TranHr  , na.rm=TRUE), 2)
  SumTranMi   <- round(sum(PlotData$TranMi  , na.rm=TRUE), 2)
  SumHours    <- round(sum(PlotData$Hours   , na.rm=TRUE), 2)
  SumMiles    <- round(sum(PlotData$Miles   , na.rm=TRUE), 2)
  SumGal      <- round(sum(PlotData$Gallons , na.rm=TRUE), 2)
  SumTranGal  <- round(sum(PlotData$TranGal , na.rm=TRUE), 2)
  SumFieldGal <- round(sum(PlotData$FieldGal, na.rm=TRUE), 2)
  
  Value <- c(SumFieldHr, SumFieldMi, SumFieldGal, SumTranHr, SumTranMi, SumTranGal, SumHours, SumMiles, SumGal)
  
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
      #png(paste(ProjectTitle, "-", PlotTitle, "-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      #p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, data=PlotData, size=I(2)) +
      #  scale_x_continuous('Longitude') + 
      #  scale_y_continuous('Latitude') +  
      #  coord_map() +
      #  opts(title = paste(ProjectTitle, PlotTitle, "\n", "Field", Field[i], FName[i])) +
      #  scale_colour_gradientn(colours = rainbow(7)) 
      labs <- plotTable(PlotData)
      #g <- tableGrob(labs)
      #grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      #dev.off()
    
      # save results for table
      rptData <- data.frame(filename = PlotTitle,
                            field    = Field[i],
                            FieldHr  = labs[1, 2],
                            FieldMi  = labs[2, 2],
                            FieldGal = labs[3, 2],
                            TransHr  = labs[4, 2],
                            TransMi  = labs[5, 2],
                            TransGal = labs[6, 2],
                            TotalHr  = labs[7, 2],
                            TotalMi  = labs[8, 2],
                            TotalGal = labs[9, 2])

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
