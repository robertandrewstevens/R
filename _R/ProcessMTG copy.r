# ProcessMTG.R
# An R script to merge and analyze MTG data
# by Robert A. Stevens and Vivian Zhang 2013
#
# Usage from command line:
# tmp>"C:\Program Files\R\R-2.15.1\bin\R.exe" CMD BATCH ProcessMTG.R
#C:\Users\qz25459\Documents\sandbox\test
# Working directory, pelase change it when you run this
setwd("C:\\Users\\rs62172\\Documents\\sandbox\\tmp\\");
# "geofence" around fields
#ShapeFileDim <- "KastensShapes.csv" # Kastens shape file dimensions
ShapeFileDim <- "PGFShapes.csv" # Premier Grain Farm shape file dimensions
# notice to change 
fieldData <- read.csv(paste("C:\\Users\\rs62172\\Documents\\sandbox\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)
str(fieldData)

library(ggplot2)    # Required for plot routines
library(maps)       # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(gridExtra)  # Required for text boxes
library(sqldf)      # Required for histogram for daily 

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

plotMetricTable <- function(PlotData) {
  # Metric table to add to Longitude/Latitude plots
  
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

plotHistTable <- function(PlotData) {
  # Table to add to Histogram plots
  HistTable <- table(ceiling(as.numeric(PlotData$GroundSpeed + 0.000001)))
  Range <- row.names(HistTable)
  Count <- HistTable
  Percentage <- round((Count/sum(HistTable))*100,2)
  labs <- cbind(Range, Percentage)
}

# Plot overall path to check
plotMtgPath <- function(MTGdata, PlotTitle) {
  if (!is.null(MTGdata$Longitude) & !is.null(MTGdata$Latitude)){
    logi = is.na(MTGdata$GroundSpeed)
    if(sum(complete.cases(MTGdata$Longitude, MTGdata$Latitude)) != 0 && length(logi[logi==FALSE])>=4) {
      # plot path with color code based on GroundSpeed
      png(paste(PlotTitle, ".png", sep=""), width=1024, height=768)
      p <- qplot(Longitude, Latitude, geom="point",color = GroundSpeed, size=I(2), data=MTGdata) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') + 
        coord_map() +
        labs(title = paste(PlotTitle)) +
        scale_colour_gradientn(colours = rainbow(7))
      g <- tableGrob(plotMetricTable(MTGdata), core.just="right")
      grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      dev.off()
      }
  }
      # plot histogram of GroundSpeed
  if (sum(complete.cases(MTGdata$GroundSpeed)) != 0){
      png(paste(PlotTitle, "-Histogram.png", sep=""), width=1024, height=768)
      p <- qplot(as.numeric(GroundSpeed), data=MTGdata, geom="histogram", binwidth=1, fill=Transport) +
        scale_x_continuous('Ground Speed (MPH)') + 
        labs(title = paste(PlotTitle))
      g <- tableGrob(plotHistTable(MTGdata), show.rownames=FALSE, core.just="right")
      grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      dev.off()
}
}

# Plot paths in each field
plotMtgField <- function(FieldDF, MTGdata, PlotTitle) {
  
  
  Field <- c(0, FieldDF$Field)
  FName <- c("", FieldDF$Notes)
  ProjectTitle <- substring(PlotTitle, 1, nchar(PlotTitle) - 16) # remove date and time
  
  Indicate = 0
  if (sum(complete.cases(MTGdata$GroundSpeed)) != 0){
  for (i in 1:length(Field)) {
    PlotData = MTGdata[MTGdata$InField == Field[i], ]
    logi = is.na(PlotData$GroundSpeed)
#    if (!is.null(PlotData$Longitude) & !is.null(PlotData$Latitude)) {
    if(sum(complete.cases(PlotData$Longitude, PlotData$Latitude)) != 0 && length(PlotData[,1])>3 && length(logi[logi==FALSE])>3) {
  # plot path with color code based on GroundSpeed
      png(paste(PlotTitle, "-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      p <- qplot(Longitude, Latitude, geom="point",color=GroundSpeed,data=PlotData, size=I(2)) +
        scale_x_continuous('Longitude') + 
        scale_y_continuous('Latitude') +  
        coord_map() +
        labs(title = paste(PlotTitle, "\n", "Field", Field[i], FName[i])) +
        scale_colour_gradientn(colours = rainbow(7)) 
      labs <- plotMetricTable(PlotData)
      g <- tableGrob(labs, core.just="right")
      grid.arrange(p,g,nrow = 1,widths = c(4.5,1)) 
      dev.off()
      
      
      # save results for table
      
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

      # plot histogram of GroundSpeed
      png(paste(PlotTitle, "-Histogram-Field-", Field[i], ".png", sep=""), width=1024, height=768)
      p <- qplot(as.numeric(GroundSpeed), geom="Histogram", data=PlotData, binwidth=1, colour = "aqua", fill = "aqua") +
        scale_x_continuous('Ground Speed (MPH)') + 
        theme(legend.position = "none") +
        labs(title = paste(PlotTitle, "\n", "Field", Field[i], FName[i]))
      #labs <- plotTable(PlotData)
      g <- tableGrob(plotHistTable(PlotData), show.rownames=FALSE, core.just="right")
      grid.arrange(p, g, nrow=1, widths=c(4.5,1))
      dev.off()
      
      histData = data.frame(
        project = ProjectTitle,
        filename = PlotTitle,
        Fname = FName[i],
        field = Field[i],
        day_field = paste(substring(PlotTitle,11,18),'_',Field[i],sep=''),
        HistTable <- table(ceiling(as.numeric(PlotData$GroundSpeed + 0.000001)))
        )
      colnames(histData)=c('project','filename','Fname','field','day_field','Range','Count')
      
      histFile = paste(ProjectTitle,"_histdata",".csv",sep = "")
      if (!file.exists(histFile)) { # if file does not exist, create file with header
        write.table(histData, histFile, sep=",", row.names = FALSE)
      }else { # otherwise append without header
        write.table(histData, histFile, sep=",", row.names = FALSE, append = TRUE, col.names = FALSE)
      }      
      Indicate = 1
      
      rptFile <- paste(ProjectTitle, ".csv", sep="")
      
      if (!file.exists(rptFile)) { # if file does not exist, create file with header
        write.table(rptData, rptFile, sep=",", row.names = FALSE)
      }else { # otherwise append without header
        write.table(rptData, rptFile, sep=",", row.names = FALSE, append = TRUE, col.names = FALSE)
      }
    }
  }
  }
  # you can comment the following code if you do not want to get individual histogram for each field for a day
  # if you keep this, when running many files, it will slow down your speed. 
  # record data into different day according to different field
#   if (Indicate == 1){
#     histData = read.csv(histFile,sep=',')
#     uni = unique (histData$day_field)
#       for (i in 1:length(uni)) {
#         index = which(histData$day_field == uni[i])
#         daytable = data.frame(histData[index,])
#         FileName = paste(histData$project[1],'-', uni[i],'histogram','.csv',sep='')
#         write.table(daytable,FileName,sep=',',row.names=FALSE,col.names=TRUE)
#         daytable = sqldf('select Fname,Range, project, day_field, sum(count) as Count from daytable group by Range')
#    # plot each day's histogram of GroundSpeed according to different field
#       png(paste(daytable$project[1],'_',daytable$day_field[1],"-Histogram", ".png", sep=""), width=1024, height=768)
#       p <- qplot(Range,Count,geom="Histogram", data=daytable,stat = 'identity', binwidth=1,colour = "aqua", fill = "aqua") +
#         scale_x_continuous("Ground Speed (MPH)") +
#         theme(legend.position = "none") +
#         labs(title = paste(daytable$project[1],daytable$day_field[1],daytable$Fname[1]))
#       g <- as.table(cbind(daytable$Range,round(100*daytable$Count/sum(daytable$Count),2)))
#       colnames(g) = c('range','percentage')
#       g = tableGrob(g,show.rownames=FALSE, core.just="right")
#       grid.arrange(p, g, nrow=1, widths=c(4.5,1))
#       dev.off()    
#   }      
#  }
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
    #NumRec  <- as.integer(tmpRec$NumRec0) + as.integer(tmpRec$NumRec1) # problem if NAs exist
    #NumNA   <- as.integer(tmpNA$NumNA0)   + as.integer(tmpNA$NumNA1)   # problem if NAs exist
    NumRec <- rowSums(tmpRec[ , -1], na.rm = TRUE)
    NumNA  <- rowSums(tmpNA[ , -1], na.rm = TRUE)
    
    summaryData1 <- data.frame(cbind(Channel, NumRec, NumNA))
    write.table(summaryData1, summaryFile, sep=",", row.names = FALSE) 
  }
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
  
  if (!is.null(filedata$Longitude) && !is.null(filedata$Latitude)){
    
  
  filedata$InField <- rep(0, length(filedata$Sample)) # assume not in a field
  filedata$InField <- as.integer(filedata$InField) # make sure integer, not logical
  
  for(i in 1:dim(fieldData)[1]) {
#    if (!is.null(Longitude) & !is.null(Latitude)){
    filedata$InField[with(filedata, fieldData$x1[i] <= Longitude & Longitude <= fieldData$x2[i] & fieldData$y1[i] <= Latitude & Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
#    }
  }

  filedata$Transport <- rep("No", length(filedata$InField))
  filedata$Transport[filedata$InField == 0] <- "Yes"
  filedata$Transport <- as.factor(filedata$Transport)
  
  plotMtgPath(filedata, filename) # plot path
  plotMtgField(fieldData, filedata, filename) # plot data in a field 
  

}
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



