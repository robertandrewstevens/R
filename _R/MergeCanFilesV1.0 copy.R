# MergeCanFilesV1.0.R
# Robert A. Stevens
# 11/04/15
# Purpose:  Investigate Functional Setting values and verify ISE reports

# Merge all MTG files in a directory

# Change path name in 'setwd' (= set Working Directory)
# make sure only MTG data csv files are located there (i.e. no "P83605680B.csv" left over)

#setwd("~/x82-225")   
setwd("~/x83-h529")   

filelist <- list.files(pattern = "*.csv")
filelist # check that you have the right directory and there are csv files there

#OutFileName <- "x82-225.csv" # output you want file name - update on each run
OutFileName <- "x83-h529.csv" # output you want file name - update on each run

# library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging

readCanFile <- function(filename) {
  # read CAN data in csv file format
  # extract the ID, Date and Time from the filename
  # example:  "Logger00-d0-c9-ea-a1-b5_2015-07-18_001303_00019_can_processed.csv"
  fileIDStart    <-  1 # file ID Start position
  fileIDEnd      <- 23 # file ID End position
  fileDateStart  <- 25 # file Date Start position
  fileDateEnd    <- 34 # file Date End position
  fileTimeStart  <- 36 # file Time Start position
  fileTimeEnd    <- 41 # file Time End position
  
  fileID   <- substring(filename, fileIDStart  , fileIDEnd  )
  fileDate <- substring(filename, fileDateStart, fileDateEnd)
  fileTime <- substring(filename, fileTimeStart, fileTimeEnd)

  filedata <- read.csv(filename, header = FALSE, as.is = TRUE)
  
  # assign variable names and file ID, Date and Time
  names(filedata) <- c("Yield", "Latitude", "Longitude", "Crop", "YCF")
  filedata$fileID <- fileID
  filedata$fileDate <- fileDate
  filedata$fileTime <- fileTime
  filedata$Source <- filename
  filedata
}

# test 
str(readCanFile(filelist[1]))

readCan <- function(filelist) {
  # read CAN csv files in a directory
  # assumes each file has the same data structure

  for (i in 1:length(filelist)) {
    filedata = readCanFile(filelist[i])
    if (i == 1) {
      batchdata <- filedata
    }
    else {
      batchdata <- rbind(batchdata, filedata)
    }
  }
  batchdata
}

canFile <- readCan(filelist)

# canFile <- arrange(canFile, fileDate, fileTime) # just to make sure they are in the right order

write.csv(canFile, OutFileName, row.names = FALSE)

rm(list = ls()) # optional - remove objects to save space
