# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens 2012
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ProcessMTG.R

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
	
	fileID         <- substring(filename, fileIDStart,   fileIDEnd  )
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

	# Create a plot with just the file header information
	png(paste("plot-0", ".png", sep = ""), width = 1024, height = 768)
	plot(c(0, 0, 1, 1), c(0, 1, 0, 1), xlab = "", ylab = "", xaxt = "n", 
		yaxt = "n", type = "n")
	text(0.5, 0.5, PlotTitle, cex = 5)
	dev.off()
	print(paste("plot ", 0, ": header"))
	
	# Go through all columns and plot their data
	for (i in 1:length(MTGdata)) {
		png(paste("plot-", i, ".png", sep=""), width = 1024, height = 768)

		if (sum(is.na(MTGdata[,i])) < length(MTGdata[,i])) {
			# Valid data; plot it
			plot(MTGdata[, i], xlab = "", ylab = names(MTGdata[i]), 
				main = paste(PlotTitle, " : ", names(MTGdata[i])), type = "l")
			print(paste("plot ", i, ": ok"))
		} else {
			# Data is invalid (all NA)
			plot(c(0, 0, 1, 1), c(0, 1, 0, 1), xlab = "", ylab = "", xaxt = "n", 
				yaxt = "n", type = "n", 
				main = paste(PlotTitle, " : ", names(MTGdata[i])))
			text(0.5, 0.5, "(no data)", cex = 5)
			print(paste("plot ", i, ": no data"))

		}
		dev.off()
	}

}

# Main program
main <- function () {

	# Read CSV files
	# (might need a way to determine whether to use "rbind" or "merge")
	print("Reading CSV files...")
	MTGfile <- read.MTG("rbind") 
	names(MTGfile) # just to check the variable names

	# Filter out any spaces in the variable names
	print("Filtering out spaces...");
	colnames(MTGfile) <- gsub(" ", "_", colnames(MTGfile))

	# Fix misspelling in GPS_Altitude
	print("Fixing misspellings...");
	MTGfile <- within(MTGfile, { 
		if (exists("GPS_Altitiude")) {
			GPS_Altitude <- GPS_Altitiude;
			rm(GPS_Altitiude)
		}
	})

	# Simple checks of variable names, structure and order
	print("Checking variable names, structure and order...");
	names(MTGfile)
	str(MTGfile)
	MTGfile <- arrange(MTGfile, fileDate, fileTime, Sample) 

	# Remove fileID so it finishes (doesn't crash) and store in temporary dataframe
	MTGfile_temp <- within(MTGfile, rm(fileID))
	
	print("Plotting each individual channel...");
	plot.MTG.var(MTGfile_temp) # plot each individual GPS/CAN channel
	rm(MTGfile_temp)           # remove temporary dataframe

	print("Manipulating data...");
	# code to locate bad values - automate data checking?
	if (exists("GroundSpeed")) {
		(maxGroundSpeed <- max(GroundSpeed,  na.rm = T))
		(minGroundSpeed <- min(GroundSpeed,  na.rm = T))
	}
	if (exists("Latitude")) {
		(maxLatitude    <- max(Latitude,     na.rm = T))
		(minLatitude    <- min(Latitude,     na.rm = T))
	}
	if (exists("Longitude")) {
		(maxLongitude   <- max(Longitude,    na.rm = T))
		(minLongitude   <- min(Longitude,    na.rm = T))
	}
	if (exists("GPS_Altitude")) {
		(maxAltitude    <- max(GPS_Altitude, na.rm = T))
		(minAltitude    <- min(GPS_Altitude, na.rm = T))
	}
	
	# combine fileDate and fileTime
	fileDateTime <- paste(fileDate, fileTime)

	# print file Dates and Times where max and min values occur
	table(fileDateTime[GroundSpeed  == maxGroundSpeed])
	table(fileDateTime[GroundSpeed  == minGroundSpeed])
	table(fileDateTime[Latitude     == maxLatitude   ])
	table(fileDateTime[Latitude     == minLatitude   ])
	table(fileDateTime[Longitude    == maxLongitude  ])
	table(fileDateTime[Longitude    == minLongitude  ])
	table(fileDateTime[GPS_Altitude == maxAltitude   ])
	table(fileDateTime[GPS_Altitude == minAltitude   ])


	# At this point, manually remove bad values from source CSV file and start over.
	# Bad values tend to be adjacent values in the same row or continue for 
	# multiple rows, so you can find more bad values by just looking.
	# Might find a way to do this internal to R and avoid having to re-read the data.

	# Round Speed in SpeedIncrement for color coding on plots
	RndSpeed <- as.factor(SpeedIncrement * round(GroundSpeed / SpeedIncrement))

	# Plot overall path to check
	print("Plotting overal path...");
	png(paste("MTGfile", ".png", sep = ""))
	qplot(Longitude, Latitude, asp = 1, geom = "point", color = RndSpeed, 
		size = I(1 / 5), data = MTGfile)
	dev.off()

	# Write the output file
	print("Writing output file...")
	write.csv(MTGfile, OutFileName)

	rm(list = ls()) # optional - remove objects to save space
	print("Finished with success.");
}

main()
