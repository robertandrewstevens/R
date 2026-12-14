# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens 2012
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ..\files\ProcessMTG_2.r

# Working directory
setwd("tmp\\");


# Update these strings on each run
PlotTitle      <- "MTG789899 20120601-20120918" # plot title
OutFileName    <- "MTG789899_20120918.csv"      # output file name
SpeedIncrement <- 5 # for plots using Speed as a color code (either 1 or 5 MPH)

library(ggplot2)    # Required for plot routines
library(plyr)       # Required for sorting dataframe to make sure in the
                    # correct order after complex merging

# Read CAN data in CSV file format
# extract the ID, Date and Time from the filename
# example:  "K83455174_20120424_132920.csv"
read.MTG.file <- function(filename) {

	fileNameLen    <- nchar(filename)    # file Name Length
	fileTimeEnd    <- fileNameLen    - 4 # file Time End position
	fileTimeStart  <- fileTimeEnd    - 5 # file Time Start position
	fileDateEnd    <- fileTimeStart  - 2 # file Date End position
	fileDateStart  <- fileDateEnd    - 7 # file Date Start position
	fileIDEnd      <- fileDateStart  - 2 # file ID End position
	fileIDStart    <- 1                  # file ID Start position
	
	fileID         <- substring(filename, fileIDStart  , fileIDEnd  )
	fileDate       <- substring(filename, fileDateStart, fileDateEnd)
	fileTime       <- substring(filename, fileTimeStart, fileTimeEnd)

	# Read the header on line 1
	filehead <- read.csv(filename, header=F, nrows=1, as.is=TRUE)

	# Read in the data starting on line 3
	filedata <- read.csv(filename, header=F, skip=2)

	# Assign variable names and file ID, Date and Time
	# Also make sure variable names are unique
	filehead <- make.unique(as.character(filehead)) 

	names(filedata)   <- filehead
	filedata$fileID   <- fileID
	filedata$fileDate <- fileDate
	filedata$fileTime <- fileTime
	filedata
}

# Read MTG CSV files in a directory
# Use combine.method = "rbind" if files have the same variables (default)
# Use combine.method = "merge" if discover files have different variables 
# (might take longer and have to sort later or add to this script)
read.MTG <- function (combine.method = "rbind") {

	filelist <- list.files(pattern = "*.csv")	
	for (i in 1:length(filelist)) {
		filedata = read.MTG.file(filelist[i])
		
		if (i == 1)
			batchdata = filedata
		else if (combine.method == "rbind")
			batchdata = rbind(batchdata, filedata)
		else
			batchdata = merge(batchdata, filedata, all = TRUE)
	}
	batchdata
}

# Plot each individual GPS/CAN channel
plot.MTG.var <- function(MTGdata) {

	for (i in 1:length(MTGdata)) {
		png(paste("plot-", i, ".png", sep=""))
		plot(MTGdata[, i], ylab = names(MTGdata[i]), main = PlotTitle)
		dev.off()
	}

}

# Main program
main <- function () {

	# Read CSV files
	# (might need a way to determine whether to use "rbind" or "merge")
	MTGfile <- read.MTG("rbind") 
	names(MTGfile) # just to check the variable names

	# Filter out any spaces in the variable names
	colnames(MTGfile) <- gsub(" ", "_", colnames(MTGfile))

	# Fix misspelling in GPS_Altitude
	MTGfile <- within(MTGfile, { 
		GPS_Altitude <- GPS_Altitiude;
		rm(GPS_Altitiude)
	})

	# Simple checks of variable names, structure and order
	names(MTGfile)
	str(MTGfile)
	MTGfile <- arrange(MTGfile, fileDate, fileTime, Sample) 

	# Remove fileID so it finishes (doesn't crash) and store in temporary dataframe
	MTGfile_temp <- within(MTGfile, rm(fileID))
	
	plot.MTG.var(MTGfile_temp) # plot each individual GPS/CAN channel
	rm(MTGfile_temp)           # remove temporary dataframe

	# code to locate bad values - automate data checking?
	(maxGroundSpeed <- max(MTGfile$GroundSpeed,  na.rm = T))
	(minGroundSpeed <- min(MTGfile$GroundSpeed,  na.rm = T))
	(maxLatitude    <- max(MTGfile$Latitude,     na.rm = T))
	(minLatitude    <- min(MTGfile$Latitude,     na.rm = T))
	(maxLongitude   <- max(MTGfile$Longitude,    na.rm = T))
	(minLongitude   <- min(MTGfile$Longitude,    na.rm = T))
	(maxAltitude    <- max(MTGfile$GPS_Altitude, na.rm = T))
	(minAltitude    <- min(MTGfile$GPS_Altitude, na.rm = T))

	# combine fileDate and fileTime
	MTGfile$fileDateTime <- paste(MTGfile$fileDate, MTGfile$fileTime)

	# print file Dates and Times where max and min values occurr
	table(MTGfile$fileDateTime[MTGfile$GroundSpeed  == maxGroundSpeed])
	table(MTGfile$fileDateTime[MTGfile$GroundSpeed  == minGroundSpeed])
	table(MTGfile$fileDateTime[MTGfile$Latitude     == maxLatitude   ])
	table(MTGfile$fileDateTime[MTGfile$Latitude     == minLatitude   ])
	table(MTGfile$fileDateTime[MTGfile$Longitude    == maxLongitude  ])
	table(MTGfile$fileDateTime[MTGfile$Longitude    == minLongitude  ])
	table(MTGfile$fileDateTime[MTGfile$GPS_Altitude == maxAltitude   ])
	table(MTGfile$fileDateTime[MTGfile$GPS_Altitude == minAltitude   ])

	# At this point, manually remove bad values from source CSV file and start over.
	# Bad values tend to be adjacent values in the same row or continue for 
	# multiple rows, so you can find more bad values by just looking.
	# Might find a way to do this internal to R and avoid having to re-read the data.

	# Round Speed in SpeedIncrement for color coding on plots
	MTGfile$RndSpeed <- as.factor(SpeedIncrement 
		* round(MTGfile$GroundSpeed / SpeedIncrement))

	# Plot overall path to check
	png(paste("MTGfile", ".png", sep = ""))
	qplot(Longitude, Latitude, asp = 1, geom = "point", color = RndSpeed, 
		size = I(1 / 5), data = MTGfile)
	dev.off()

	# Write the output file
	write.csv(MTGfile, OutFileName)

	rm(list = ls()) # optional - remove objects to save space
}

main()
