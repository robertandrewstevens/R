# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens 2013
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ProcessMTG.R

# Working directory
# setwd("C:\\Users\\rs62172\\My Documents\\sandbox\\tmp");
setwd("C:\\Data\\P61701243")
list.files(pattern = "*.csv")

mtgData <- read.csv("P61701243C.csv")
str(mtgData)
names(mtgData)


# "geofence" around fields
#ShapeFileDim <- "KastensShapes.csv" # shape file dimensions
#fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
#fieldData$Notes <- as.character(fieldData$Notes)
#filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
#filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
#for(i in 1:dim(fieldData)[1]) {
#  filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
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



# Create a pseudo Data Dictionary - summary of each variable with units
fileSummary <- function (mtgData, fileTitle, varUnits) {

  varUnits[1] <- "None" # replace "NA" so it has a value
  varUnits <- as.data.frame(as.matrix(as.character(varUnits)))
  names(varUnits) <- c("Units")
  newNames <- cbind(names(mtgData), varUnits)
  Channel <- paste(newNames[, 1], " (", newNames[, 2], ")", sep="")
  
  NumRec <- unlist(lapply(mtgData, function(x) length(x)))
  NumNA <- unlist(lapply(mtgData, function(x) sum(is.na(x))))

  ProjectTitle <- substring(fileTitle, 1, nchar(fileTitle) - 16) # remove date and time
  summaryFile <- paste(ProjectTitle, "Summary.csv", sep="")
  
  if (!file.exists(summaryFile)) { # if file does not exist, create file with header
    summaryData1 <- data.frame(cbind(Channel, NumRec, NumNA))
    write.table(summaryData1, summaryFile, sep=",", row.names = FALSE)
  }
  else { # read file, merge and write merged file
    summaryData0 <- read.csv(summaryFile, as.is = TRUE)
    tmpRec0 <- data.frame(Channel = summaryData0$Channel, NumRec0 = as.integer(summaryData0$NumRec), row.names = NULL)
    tmpRec1 <- data.frame(Channel = Channel, NumRec1 = NumRec, row.names = NULL)
    tmpRec <- merge(tmpRec0, tmpRec1, all = TRUE)

    tmpNA0 <- data.frame(Channel = summaryData0$Channel, NumNA0 = as.integer(summaryData0$NumNA), row.names = NULL)
    tmpNA1 <- data.frame(Channel = Channel, NumNA1 = NumNA, row.names = NULL)
    tmpNA <- merge(tmpNA0, tmpNA1, all = TRUE)
    
    Channel <- as.character(tmpRec$Channel)
    NumRec <- rowSums(tmpRec[ , -1], na.rm = TRUE)
    NumNA  <- rowSums(tmpNA[ , -1], na.rm = TRUE)
    
    summaryData1 <- data.frame(cbind(Channel, NumRec, NumNA))
    write.table(summaryData1, summaryFile, sep=",", row.names = FALSE) 
  }
}

readPlotMtgFile <- function(filename) {


  
}





