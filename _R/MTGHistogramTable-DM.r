# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens 2013
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ProcessMTG.R

# Working directory
# setwd("C:\\Users\\rs62172\\My Documents\\sandbox\\tmp");
setwd("C:\\Data\\K97707456B")
list.files(pattern = "*.csv")

# "geofence" around fields
ShapeFileDim <- "KastensShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)

library(rpart)

readPlotMtgFile <- function(filename) {

  # read CAN data in csv file format
  # read the header on line 1
  filehead <- read.csv(filename, header=F, nrows=1, as.is = TRUE)
  # read the units on line 2
  units <- read.csv(filename, header=F, skip=1, nrows=1, as.is = TRUE)
  # read in the data starting on line 3
  filedata <- read.csv(filename, header=F, skip=2, as.is = TRUE)
  # assign variable names and file ID, Date and Time
  filehead <- make.unique(as.character(filehead)) # make sure variable names are unique
  names(filedata) <- filehead
  colnames(filedata) <- gsub(" ", "_", colnames(filedata)) # take out any spaces in the variable names
  
  filename <- gsub(".csv", "", filename) # remove ".csv" from file names
  
  #plotMtgVar(filedata, filename, units) # plot each individual GPS/CAN channel

  #fileSummary(filedata, filename, units) # create a pseudo Data Dictionary for the directory
  
  # Fix missspelling in "GPS_Altitiude"
  # Rename "MG_Longitude" or "MGLong" to "Longitude" for geographic plots
  # Rename "MG_Latitude" or "MGLat" to "Latitude" for geographic plots
  filedata <- within(filedata, {
  
    if(!is.null(filedata$GPS_Altitiude)) {
      GPS_Altitude <- GPS_Altitiude
      rm(GPS_Altitiude)
    }
  
    if(!is.null(filedata$MG_Longitude)) {  
      Longitude <- MG_Longitude
      rm(MG_Longitude)
    } else if(!is.null(filedata$MGLong)) {  
      Longitude <- MGLong
      rm(MGLong)
    }
    
    if(!is.null(filedata$MG_Latitude)) { 
      Latitude <- MG_Latitude
      rm(MG_Latitude)
    } else if (!is.null(filedata$MGLat)) { 
        Latitude <- MGLat
        rm(MGLat)
    }
  
    #if(!is.null(filedata$Lat)) { # on Premier Sprayer
    #  Latitude <- Lat
    #  rm(Lat)
    #}
    #if(!is.null(filedata$Lon)) {  # on Premier Sprayer
    #  Longitude <- Lon
    #  rm(Lon)
    #}
  })
  
  filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
  filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
  
  for(i in 1:dim(fieldData)[1]) {
    filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
  }

  filedata$Transport <- rep("No", length(filedata$InField))
  filedata$Transport[filedata$InField == 0] <- "Yes"
  filedata$Transport <- as.factor(filedata$Transport)
  
  set.seed(123)
  MtgData.rp <- rpart(Transport ~ GroundSpeed, data= filedata)
  print(MtgData.rp)
  summary(MtgData.rp)
  
  png("DataMiningExample.png", width = 1024, height = 768)
  plot(MtgData.rp)
  text(MtgData.rp)
  dev.off()
  
  SpeedLT12.8 <- rep(0, length(filedata$GroundSpeed))
  SpeedLT12.8[filedata$GroundSpeed > 12.8312] <- 1
  print(table(filedata$Transport, SpeedLT12.8))
  
}

readMtg <- function () {
  # read MTG csv files in a directory
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    cat("Reading", filelist[i], "\n")
    fileData = readPlotMtgFile(filelist[i])
  }
}

# Main program
main <- function () {

  #plotTitle()
  
	# Read, plot and process CSV files
	readMtg() 

	rm(list = ls()) # optional - remove objects to save space
	print("Finished with success.")
}

# Call main program
main()
