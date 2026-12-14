# Merge all MTG report files in a directory

# Change path name in 'setwd' (= set Working Directory)
# make sure only MTG report csv files are located there (i.e. no "MtgReport.csv" left over)
setwd("C:\\Data\\_Report")   
list.files(pattern = "*.csv")   # check that you have the right directory and there are csv files there
OutputFileName <- "MtgReport.csv" # output you want file name - update on each run

# need to create a metadata file for each file:  farm, vehicle type, vehicle ID, MTG #...
# use 'merge' (SQL join) with another CSv file?

# library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging

readMtgRptFile <- function(filename) {
  # read report data in csv file format
  filedata <- read.csv(filename, header=T)
  filedata$Report <- filename
  filedata
}

readMtgRpt <- function () 
{
  # read MTG csv files in a directory and merge them together
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    fileData = readMtgRptFile(filelist[i])
    if (i == 1) {
      mergedData = fileData
    }
    else {
      mergedData = rbind(mergedData, fileData)
    }
  }
  mergedData
}

RptFile <- readMtgRpt() 
str(RptFile)

# extract the ID, Date and Time from the filename
# example:  "K83455174_20120424_132920.csv"
RptFile <- within(RptFile, {
  filename <- as.character(filename)
  fileNameLen    <- nchar(filename)    # file Name Length
  fileTimeEnd    <- fileNameLen        # file Time End position
  fileTimeStart  <- fileTimeEnd    - 5 # file Time Start position
  fileDateEnd    <- fileTimeStart  - 2 # file Date End position
  fileDateStart  <- fileDateEnd    - 7 # file Date Start position
  fileIDEnd      <- fileDateStart  - 2 # file ID End position
  fileIDStart    <- 1                  # file ID Start position
  fileID   <- substring(filename, fileIDStart  , fileIDEnd  )
  fileDate <- substring(filename, fileDateStart, fileDateEnd)
  fileTime <- substring(filename, fileTimeStart, fileTimeEnd)
})

str(RptFile)

FileMetaData <- read.csv("C:\\Data\\FileMetaData.csv", header=T)
str(FileMetaData)

Report <- merge(RptFile, FileMetaData, by=c("Report"))
str(Report)

write.csv(Report, paste("C:\\Data\\", OutputFileName, sep=""))

rm(list = ls()) # optional - remove objects to save space
