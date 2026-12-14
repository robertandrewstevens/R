#title:   Process Sugar Cane CAN files in CSV format
#author:  Robert A. Stevens
#date:    Tuesday, March 28, 2017
#output:  csv file

library(plyr) # sort dataframe to make sure in the correct order

OutFileName <- "FL-dir5_.csv" # output you want file name - update on each run
canLocation <- "~/SugarCane/CAN/" # update on each run
setwd(canLocation)


fileList <- list.files(pattern = "*.csv")
#fileList # check to make sure no other csv files are in the file list


#testData <- read.csv(fileList[1], header = TRUE, as.is = TRUE)
#str(testData)
#summary(testData)

downsample <- function(rawSignal, rawTime, downTime) {

  n <- length(rawSignal)
  missing <- sum(is.na(rawSignal))
  
  #if(n == missing) { 
  if(n - missing > 1) {
    downSignal <- approx(rawTime, rawSignal, xout = downTime, method = "linear")$y
  } else {
    downSignal <- rep(NA, length(downTime))
  }
  downSignal
}

readCanFile2 <- function(filename) {
  # read CAN data in csv file format
  # extract the ID, Date and Time from the filename
  # example:  "Logger00-d0-c9-ea-8f-cd_2016-01-22_085928_00012_can.csv"
  #            1234567890123456789012345678901234567890123456799012345
  fileIDStart   <-  1 # file ID Start position
  fileIDEnd     <- 23 # file ID End position
  fileDateStart <- 25 # file Date Start position
  fileDateEnd   <- 34 # file Date End position
  fileTimeStart <- 36 # file Date Start position
  fileTimeEnd   <- 41 # file Date End position
  fileSeqStart  <- 43 # file Date Start position
  fileSeqEnd    <- 47 # file Date End position
  
  fileID   <- substring(filename, fileIDStart  , fileIDEnd  )
  fileDate <- substring(filename, fileDateStart, fileDateEnd)
  fileTime <- substring(filename, fileTimeStart, fileTimeEnd)
  fileSeq  <- substring(filename, fileSeqStart , fileSeqEnd)
  
  filedata <- read.csv(filename, header = TRUE, as.is = TRUE)
  filedata$fileID   <- fileID
  filedata$fileDate <- fileDate
  filedata$fileTime <- fileTime
  filedata$fileSeq  <- fileSeq
  
  
  # remove known outliers
  #filedata$X1C.FEF3.Lat[filedata$X1C.FEF3.Lat > 200] <- NA
  #filedata$X1C.FEF3.Lon[filedata$X1C.FEF3.Lon > 200] <- NA
  
  names(filedata)[1] <- "Timestamp"
  filedata
}



readCan2 <- function(filelist) {
  # read CAN csv files in a directory
  # assumes each file has the same data structure
  
  for(i in 1:length(filelist)) {
    filedata <- readCanFile2(filelist[i])
    filedata <- mergeCanMf(filedata)
    if(i == 1) {
      batchdata <- filedata
    }
    else {
      batchdata <- rbind(batchdata, filedata)
    }
  }
  batchdata
}


mergeCanMf <- function(filedata) {

  N          <- length(filedata$Timestamp)
  filedata   <- arrange(filedata, Timestamp) # make sure it is sorted (should already be)
  timeStart  <- floor(filedata$Timestamp[1])
  timeEnd    <- floor(filedata$Timestamp[N])
  Timestamp  <- timeStart:timeEnd
  
  inNames    <- names(filedata)
  lenNames   <- length(inNames)

  outData <- as.data.frame(matrix(0, nrow = length(Timestamp), ncol = lenNames)) # OK to use 0 as initial value?
  names(outData) <- inNames
  outData$Timestamp <- Timestamp 
  
  for(i in seq_along(inNames)) {
    # skip first variable = Timestamp
    if(i > 1) {
      if(i < (lenNames - 4)) { # CAN file values
        outData[ , i] <- downsample(filedata[ , i], filedata$Timestamp, outData$Timestamp)
      } else {   # "downsample" too - 4 variables created from file name
        outData[ , i] <- rep(filedata[1, i], length(outData$Timestamp))
      }
    }
  }

  outData
}


#canFile <- readCan2(fileList[1]) # for testing/development
canFile <- readCan2(fileList)
str(canFile)
#canFile <- arrange(canFile, Timestamp) # just to make sure they are in the right order

#summary(canFile$X0xD3.CalNumber3..count.) # for checking


setwd("~")
write.csv(canFile, OutFileName, row.names = FALSE)
OutFileName # just to spit it back out as a reminder when looking for it in the last "setwd" location
