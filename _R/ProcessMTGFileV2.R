# Process individual MTG files in a directory

setwd("C:\\Data\\K48308139A")
list.files(pattern = "*.csv")

ProjectTitle <- "K48308139A" # plot title - update on each run
ShapeFileDim <- "KastensShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)
#OutFileName <- "MTG789899_20121003.csv" # output file name - update on each run

library(ggplot2) # required for plot routines
library(maps) # required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging
library(grid) # for arrows
library(gridExtra) # for text boxes

readPlotMtgFile <- function(filename, fieldData, FileNum) {
  # read CAN data in csv file format
  # read the header on line 1
  filehead <- read.csv(filename, header=F, nrows=1, as.is = TRUE)
  # read in the data starting on line 3
  filedata <- read.csv(filename, header=F, skip=2)
  # assign variable names and file ID, Date and Time
  filehead <- make.unique(as.character(filehead)) # make sure variable names are unique
  names(filedata) <- filehead
  colnames(filedata) <- gsub(" ", "_", colnames(filedata)) # take out any spaces in the variable names
  
  filename <- gsub(".csv", "", filename) # remove ".csv" from file names
  
  plotMtgVar(filedata, filename) # plot each individual GPS/CAN channel
  
  plotMtgPath(filedata, filename) # plot path
  
  filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
  filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
  
  for(i in 1:dim(fieldData)[1]) {
    filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
  }
  
  plotMtgField(fieldData, filedata, filename) # plot data in a field
  
  reportMtg(filedata, FileNum)
  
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

plotMtgPath <- function(MTGdata, PlotTitle) {
  # Plot overall path to check
  if(sum(complete.cases(MTGdata$Longitude, MTGdata$Latitude)) != 0) {
    png(paste(ProjectTitle, "-", PlotTitle, ".png", sep=""), width=1024, height=768)
    print(qplot(Longitude, Latitude, geom="point", color=GroundSpeed, size=I(1/5), data=MTGdata) +
      scale_x_continuous('Longitude') + 
      scale_y_continuous('Latitude') + 
      coord_map() +
      opts(title = paste(ProjectTitle, PlotTitle)) +
      scale_colour_gradientn(colours = rainbow(7))
    )
    # Need to make MG_Latitude/MG_Longitude and Latitude/Longitude consistent between MTG files
    # qplot(MG_Longitude, MG_Latitude, geom="point", color=RndSpeed, size=I(1/5), data=MTGfile) + coord_equal()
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
      x.min <- min(PlotData$Longitude)
      x.max <- max(PlotData$Longitude)
      y.min <- min(PlotData$Latitude )
      y.max <- max(PlotData$Latitude )
      png(paste(ProjectTitle, "-", PlotTitle, "-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      print(qplot(Longitude, Latitude, geom="point", color=GroundSpeed, data=PlotData, size=I(2)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        opts(title = paste(ProjectTitle, PlotTitle, "\n", "Field", Field[i], FName[i])) +
        scale_colour_gradientn(colours = rainbow(7)) +
        geom_segment(aes(x=x.min, y=y.min, xend=x.max, yend=y.min), colour="black") +
        annotate("text", x=x.max, y=y.min, label=c("X Dist"), colour="black", size=3, hjust=0.0, vust=0.5)  +
        geom_segment(aes(x=x.min, y=y.min, xend=x.min, yend=y.max), colour="black") +
        annotate("text", x=x.min, y=y.max, label=c("Y Dist"), colour="black", size=3, hjust=0.5, vjust=0)
        # geom_line(aes(x=x, y=y, group=id), data=xline, colour="black") # try geom_segment with arrow
      )
      dev.off()
    }
  }
}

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
  
  ##### restart here!!!
  
  if (FileNum == 1) {
    write.csv(SumTable, paste(ProjectTitle, "-", FileNum, ".txt", sep=""), sep=",") # start write with header
  }
  # append without header
  
}


readMtg <- function (fieldData) 
{
  # read MTG csv files in a directory
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    fileData = readPlotMtgFile(filelist[i], fieldData, i)
  }
}

readMtg(fieldData) # call function 'readMtg' which calls function 'readPlotMtgFile' for each csv file



# need to save file with fixed names (MG_Latitude, MG_Longitude, Altitiude)
# also create a data dictionary - for the variables found in the data set
# and generate a summary report for # records, time, distance, in field vs. out-of-field
# save report and merge with other vehicles

# fix missspelling in GPS_Altitude
MTGfile <- within(MTGfile, {
  GPS_Altitude <- GPS_Altitiude
  rm(GPS_Altitiude)
  }
)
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



write.csv(MTGfile, OutFileName)

rm(list = ls()) # optional - remove objects to save space
