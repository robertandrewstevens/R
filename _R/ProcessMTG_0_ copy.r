# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens 2013
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ProcessMTG.R

# Working directory
setwd("C:\\Users\\rs62172\\My Documents\\sandbox\\tmp");
ShapeFileDim <- "PGFShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)

# Update these strings on each run
#PlotTitle      <- "MTG789899 20120601-20120918" # plot title - update on each run
                                                # or pass as parameter from Perl to R

library(ggplot2)    # Required for plot routines
library(maps)       # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(gridExtra)  # Required for text boxes

# Create title slide for PPT/pdf file
#plotTitle <- function(MTGdata) {
#
	# Create a plot with just the file header information
#	png(paste("plot-0", ".png", sep = ""), width = 1024, height = 768)
#	plot(c(0, 0, 1, 1), c(0, 1, 0, 1), xlab = "", ylab = "", xaxt = "n", 
#		yaxt = "n", type = "n")
#	text(0.5, 0.5, PlotTitle, cex = 5)
#	dev.off()
#	print(paste("plot ", 0, ": header"))
#}

# Plot each individual GPS/CAN channel
plotMtgVar <- function(MTGdata, PlotTitle, PlotUnits) {
# Go through all columns and plot their data
	for (i in 1:length(MTGdata)) { # change to "2:length(MTGdata)" to eliminate "Sample" plot?
		png(paste(PlotTitle, "-", names(MTGdata[i]), ".png", sep=""), width = 1024, height = 768)
		if (sum(is.na(MTGdata[, i])) < length(MTGdata[, i])) { # Valid data; plot it
			plot(MTGdata[, i], xlab = "", ylab = names(MTGdata[i]), 
				main = paste(PlotTitle, " : ", names(MTGdata[i]), " (", PlotUnits[i], ")", sep=""), type = "l")
			print(paste("plot ", names(MTGdata[i]), ": ok"))
		} else { # Data is invalid (all NA)
			plot(c(0, 0, 1, 1), c(0, 1, 0, 1), xlab = "", ylab = "", xaxt = "n", 
				yaxt = "n", type = "n", 
				main = paste(PlotTitle, " : ", names(MTGdata[i]), " (", PlotUnits[i], ")", sep=""))
			text(0.5, 0.5, "(no data)", cex = 5)
			print(paste("plot ", names(MTGdata[i]), ": no data"))
		}
		dev.off()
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
    Gallons <- 0 # Fuel Use (Liters/Hour, except Sprayers are in Gal/Hour)
    
    if(!is.null(PlotData$FuelRate)) { 
      Gallons <- FuelRate/(3.78541*60*60) # 1 Gal = 3.78541L, convert hours to seconds
    }
    if(!is.null(PlotData$CAN_FuelRate)) { 
      Gallons <- CAN_FuelRate/(3.78541*60*60) # 1 Gal = 3.78541L, convert hours to seconds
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


# Plot overall path to check
plotMtgPath <- function(MTGdata, PlotTitle) {
  if(sum(complete.cases(MTGdata$Longitude, MTGdata$Latitude)) != 0) {
    png(paste(PlotTitle, ".png", sep=""), width=1024, height=768)
    p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, size=I(2), data=MTGdata) +
      scale_x_continuous('Longitude') + 
      scale_y_continuous('Latitude') + 
      coord_map() +
      opts(title = paste(PlotTitle)) +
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
      png(paste(PlotTitle, "-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      p <- qplot(Longitude, Latitude, geom="point", color=GroundSpeed, data=PlotData, size=I(2)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste(PlotTitle, "\n", "Field", Field[i], FName[i])) +
        scale_colour_gradientn(colours = rainbow(7)) 
      labs <- plotTable(PlotData)
      g <- tableGrob(labs)
      grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      dev.off()
      
      # save results for table
      ProjectTitle <- substring(PlotTitle, 1, nchar(PlotTitle) - 16) # remove date and time
      
      rptData <- data.frame(
        project  = ProjectTitle,
        filename = PlotTitle,
        field    = Field[i],
        FieldHr  = labs[1, 2],
        FieldMi  = labs[2, 2],
        FieldGal = labs[3, 2],
        TransHr  = labs[4, 2],
        TransMi  = labs[5, 2],
        TransGal = labs[6, 2],
        TotalHr  = labs[7, 2],
        TotalMi  = labs[8, 2],
        TotalGal = labs[9, 2]
      )
      
      rptFile <- paste(ProjectTitle, ".csv", sep="")
      
      if (!file.exists(rptFile)) { # if file does not exist, create file with header
        write.table(rptData, rptFile, sep=",", row.names = FALSE)
      }
      else { # otherwise append without header
        write.table(rptData, rptFile, sep=",", row.names = FALSE, append = TRUE, col.names = FALSE)
      }
    }
  }
}

# Create a pseudo Data Dictionary - summary of each variable with units
fileSummary <- function (MTGdata, fileTitle, varUnits) {
  
  ProjectTitle <- substring(fileTitle, 1, nchar(fileTitle) - 16) # remove date and time
  
  varUnits[1] <- "None" # replace "NA" to it has a value
  varUnits <- as.data.frame(as.matrix(as.character(varUnits)))
  names(varUnits) <- c("Units")
  #print(cbind(varUnits))
  #print(cbind(names(MTGdata)))
  print(cbind(names(MTGdata), varUnits))
  
  NumRec <- unlist(lapply(MtgData, function(x) length(x)))
  #names(NumRec) <- names(MTGdata)
  NumNA <- unlist(lapply(MtgData, function(x) sum(is.na(x))))
  #names(NumNA) <- names(MTGdata)
  print(cbind(NumRec, NumNA))
  #rowNames <- paste(names(MTGdata), " (", varUnits, ")", sep="")
  Channel <- names(MTGdata)
  
  #summaryData <- data.frame(
  #  Channel = names(MTGdata),
  #  Units = varUnits,
  #  Records = NumRec,
  #  Missing = NumNA
  #)
  
  #summaryData <- data.frame(cbind(Channel, varUnits, NumRec, NumNA)) # number elements in varUnits off???
  summaryData <- data.frame(cbind(Channel, NumRec, NumNA))
  
  summaryFile <- paste(ProjectTitle, "Summary.csv", sep="")
  
  if (!file.exists(summaryFile)) { # if file does not exist, create file with header
    #write.table(rptData, rptFile, sep=",", row.names = FALSE)
    write.table(summaryData, summaryFile, sep=",", row.names = FALSE)
  }
  #else { # read file, merge and write appended file
  #  summaryFile <- read.table(summaryFile, sep=",")
  #  summaryFile <- merge(summaryFile, summaryData, all = TRUE)
  #  #write.table(rptData, rptFile, sep=",", row.names = FALSE, append = TRUE, col.names = FALSE)
  #  write.table(summaryData, summaryFile, sep=",") 
  #}
}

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
  
  plotMtgVar(filedata, filename, units) # plot each individual GPS/CAN channel

  fileSummary(filedata, filename, units) # create a pseudo Data Dictionary for the directory
  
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

  plotMtgPath(filedata, filename) # plot path
  plotMtgField(fieldData, filedata, filename) # plot data in a field 
  
  #filedata
}

readMtg <- function () {
  # read MTG csv files in a directory
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    fileData = readPlotMtgFile(filelist[i])
  }
}

# Main program
main <- function () {

  #plotTitle()
  
	# Read, plot and process CSV files
	readMtg() 

	# Simple checks of variable names, structure and order
	#print("Checking variable names, structure and order...");
	#names(MTGfile)
	#str(MTGfile)
	#MTGfile <- arrange(MTGfile, fileDate, fileTime, Sample) 
	
	#print("Plotting each individual channel...");
	#plot.MTG.var(MTGfile_temp) # plot each individual GPS/CAN channel
	#rm(MTGfile_temp)           # remove temporary dataframe

	#print("Manipulating data...");
	# code to locate bad values - automate data checking?
	#if (exists("GroundSpeed")) {
	#	(maxGroundSpeed <- max(GroundSpeed,  na.rm = T))
	#	(minGroundSpeed <- min(GroundSpeed,  na.rm = T))
	#}
	#if (exists("Latitude")) {
	#	(maxLatitude    <- max(Latitude,     na.rm = T))
	#	(minLatitude    <- min(Latitude,     na.rm = T))
	#}
	#if (exists("Longitude")) {
	#	(maxLongitude   <- max(Longitude,    na.rm = T))
	#	(minLongitude   <- min(Longitude,    na.rm = T))
	#}
	#if (exists("GPS_Altitude")) {
	#	(maxAltitude    <- max(GPS_Altitude, na.rm = T))
	#	(minAltitude    <- min(GPS_Altitude, na.rm = T))
	#}
	
	# combine fileDate and fileTime
	#fileDateTime <- paste(fileDate, fileTime)

	# print file Dates and Times where max and min values occur
	#table(fileDateTime[GroundSpeed  == maxGroundSpeed])
	#table(fileDateTime[GroundSpeed  == minGroundSpeed])
	#table(fileDateTime[Latitude     == maxLatitude   ])
	#table(fileDateTime[Latitude     == minLatitude   ])
	#table(fileDateTime[Longitude    == maxLongitude  ])
	#table(fileDateTime[Longitude    == minLongitude  ])
	#table(fileDateTime[GPS_Altitude == maxAltitude   ])
	#table(fileDateTime[GPS_Altitude == minAltitude   ])


	# At this point, manually remove bad values from source CSV file and start over.
	# Bad values tend to be adjacent values in the same row or continue for 
	# multiple rows, so you can find more bad values by just looking.
	# Might find a way to do this internal to R and avoid having to re-read the data.

	# Round Speed in SpeedIncrement for color coding on plots
	#RndSpeed <- as.factor(SpeedIncrement * round(GroundSpeed / SpeedIncrement))

	# Plot overall path to check
	#print("Plotting overal path...");
	#png(paste("MTGfile", ".png", sep = ""))
	#qplot(Longitude, Latitude, asp = 1, geom = "point", color = RndSpeed, 
	#	size = I(1 / 5), data = MTGfile)
	#dev.off()

	# Write the output file
	#print("Writing output file...")
	#write.csv(MTGfile, OutFileName)

	rm(list = ls()) # optional - remove objects to save space
	print("Finished with success.")
}

# Call main program
main()
