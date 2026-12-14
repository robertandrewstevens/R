# Merge all MERGED MTG files in a directory, i.e., after all individual files have been merged

# Change path name in 'setwd' (= set Working Directory)
# make sure only MTG data csv files are located there (i.e. no "P83605680B.csv" left over)
setwd("C:\\Data\\P83605680")   
list.files(pattern = "*.csv")   # check that you have the right directory and there are csv files there
OutFileName <- "P83605680.csv" # output you want file name - update on each run


library(plyr) # required for sorting dataframe to make sure in the correct order after complex merging

read.MTG.file.m <- function(filename) {
  # read CAN data in csv file format
  # extract the ID, Date and Time from the filename
  # example:  "K83455174_20120424_132920.csv"
  #fileNameLen    <- nchar(filename)    # file Name Length
  #fileTimeEnd    <- fileNameLen    - 4 # file Time End position
  #fileTimeStart  <- fileTimeEnd    - 5 # file Time Start position
  #fileDateEnd    <- fileTimeStart  - 2 # file Date End position
  #fileDateStart  <- fileDateEnd    - 7 # file Date Start position
  #fileIDEnd      <- fileDateStart  - 2 # file ID End position
  #fileIDStart    <- 1                  # file ID Start position
  #fileID   <- substring(filename, fileIDStart  , fileIDEnd  )
  #fileDate <- substring(filename, fileDateStart, fileDateEnd)
  #fileTime <- substring(filename, fileTimeStart, fileTimeEnd)
  # read the header on line 1
  #filehead <- read.csv(filename, header=F, nrows=1, as.is = TRUE)
  # read in the data starting on line 3
  #filedata <- read.csv(filename, header=F, skip=2)
  filedata <- read.csv(filename, header=TRUE)
  # assign variable names and file ID, Date and Time
  #filehead <- make.unique(as.character(filehead)) # make sure variable names are unique
  #names(filedata) <- filehead
  #filedata$fileID <- fileID
  #filedata$fileDate <- fileDate
  #filedata$fileTime <- fileTime
  filedata
}

read.MTG.m <- function (combine.method = "rbind") 
{
  # read MTG csv files in a directory
  # use combine.method = "rbind" if files have the same variables (the default, hopefully)
  # use combine.method = "merge" if discover files have different variables (might take longer and have to sort later or add to this script)
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    filedata = read.MTG.file.m(filelist[i])
    if (i == 1) {
      batchdata = filedata
    }
    else if(combine.method == "rbind") {
      batchdata = rbind(batchdata, filedata)
    }
    else {
      batchdata = merge(batchdata, filedata, all = TRUE)
    }
  }
  batchdata
}

MTGfile <- read.MTG.m("merge") # try with "rbind" and if it crashes, change to "merge"
MTGfile <- arrange(MTGfile, fileDate, fileTime, Sample) # put the data in the correct time order
write.csv(MTGfile, OutFileName)

rm(list = ls()) # optional - remove objects to save space
