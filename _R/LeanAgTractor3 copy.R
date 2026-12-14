# Process MTG files in a directory for Lean Ag Inititive metrics
# First try using CAN data to align with JDLink

setwd("C:\\Data\\P94601280B")
list.files(pattern = "*.csv")

read.MTG.file <- function(filename) {
  # read CAN data in csv file format
  # extract the ID, Date and Time from the filename
  # example:  "K83455174_20120424_132920.csv"
  fileNameLen    <- nchar(filename)    # file Name Length
  fileTimeEnd    <- fileNameLen    - 4 # file Time End position
  fileTimeStart  <- fileTimeEnd    - 5 # file Time Start position
  fileDateEnd    <- fileTimeStart  - 2 # file Date End position
  fileDateStart  <- fileDateEnd    - 7 # file Date Start position
  fileIDEnd      <- fileDateStart  - 2 # file ID End position
  fileIDStart    <- 1                  # file ID Start position
  fileID   <- substring(filename, fileIDStart  , fileIDEnd  )
  fileDate <- substring(filename, fileDateStart, fileDateEnd)
  fileTime <- substring(filename, fileTimeStart, fileTimeEnd)
  # read the header on line 1
  filehead <- read.csv(filename, header=F, nrows=1, as.is = TRUE)
  # read in the data starting on line 3
  MTGfile <- read.csv(filename, header=F, skip=2)
  # assign variable names and file ID, Date and Time
  filehead <- make.unique(as.character(filehead)) # make sure variable names are unique
  names(MTGfile) <- filehead
  MTGfile$fileID <- fileID
  MTGfile$fileDate <- fileDate
  MTGfile$fileTime <- fileTime
  MTGfile
}

read.MTG <- function (combine.method = "rbind") 
{
  # read MTG csv files in a directory
  # use combine.method = "rbind" if files have the same variables (the default, hopefully)
  # use combine.method = "merge" if discover files have different variables (might take longer and have to sort later or add to this script)
  filelist <- list.files(pattern = "*.csv")
  for (i in 1:length(filelist)) {
    MTGfile = read.MTG.file(filelist[i])
    if (i == 1) {
      batchdata = MTGfile
    }
    else if(combine.method == "rbind") {
      batchdata = rbind(batchdata, MTGfile)
    }
    else {
      batchdata = merge(batchdata, MTGfile, all = TRUE)
    }
  }
  batchdata
}

MTGfile <- read.MTG("rbind") # might need a way to determine whether to use "rbind" or "merge"
colnames(MTGfile) <- gsub(" ", "_", colnames(MTGfile)) # replace any spaces with underscores in the variable names
colnames(MTGfile) <- gsub("-", "", colnames(MTGfile)) # take out any hyphens in the variable names

str(MTGfile)
names(MTGfile)
dim(MTGfile)

summary(MTGfile$EngineSpeed)
summary(MTGfile$WheelBasedVehicleSpeed)
summary(MTGfile$RearPTOOutputShaftSpeed)
summary(MTGfile$FrontPTOOutputShaftSpeed)
summary(MTGfile$GroundSpeed)

MTGfile$State <- rep("Unknown", dim(MTGfile)[1]) # Initialize to "Unknown"

# Idle = Eng Spd > 500 AND Wheel Spd = 0 AND Rear PTO Spd < 200
# Idle = Eng Spd > 500 AND Wheel Spd = 0 AND Rear PTO Spd < 200 AND Frt PTO Spd < 200
# Working = Wheel Spd > 0 AND Wheel Spd < 20 kph OR Wheel Spd = 0 AND Rear PTO Spd > 200
# Working = Wheel Spd > 0 AND Wheel Spd < 20 kph OR Wheel Spd = 0 AND Rear PTO Spd > 200 OR Wheel Spd = 0 AND Frt PTO Spd > 200
# Transport = Wheel Spd > 20 kph

MTGfile <- within(MTGfile, {
  State[
    (EngineSpeed > 500) & 
    (WheelBasedVehicleSpeed == 0.0) & 
    (RearPTOOutputShaftSpeed < 200)] <- "Idle"
  State[ 
    (
      (WheelBasedVehicleSpeed >  0.0) &
      (WheelBasedVehicleSpeed < 20.0)
    )
    |
    (
      (WheelBasedVehicleSpeed == 0.0) &
      (RearPTOOutputShaftSpeed >= 200)
    )] <- "Working"
  State[WheelBasedVehicleSpeed > 20.0] <- "Transport"
})

table(MTGfile$State)

calcMetrics <- function(MTGfile, source) {
  MinRun <- (1/60)*dim(MTGfile)[1] # assume 1 second per record
  MinWork <- (1/60)*table(MTGfile$State)["Working"] 
  MinIdle <- (1/60)*table(MTGfile$State)["Idle"]
  MinTran <- (1/60)*table(MTGfile$State)["Transport"]
  MinUnkn <- (1/60)*table(MTGfile$State)["Unknown"]
  MPH <- with(MTGfile, mean(GroundSpeed[State == "Working"], na.rm = TRUE))
  
  if(source == 1) {
    cat("Using JDLink definitions with CAN channels\n",
        "1. Minutes running versus shut off =", round(MinRun, 0), "\n",
        "2. Minutes under load during running time =",  round(MinWork, 0), "\n",
        "3. Minutes idle when running time in idle state =",  round(MinIdle, 0), "\n",
        "4. Minutes roading time in transportation =", round(MinTran, 0), "\n",
        "5. Minutes unknown =",  round(MinUnkn, 0), "\n",
        "6. Miles per hour = ", round(MPH, 1), "\n")
  }
  else {
    cat("Using only GPS channels\n",
        "1. Minutes running versus shut off =", round(MinRun, 0), "\n",
        "2. Minutes under load during running time =",  round(MinWork, 0), "\n",
        "3. Minutes idle when running time in idle state =",  round(MinIdle, 0), "\n",
        "4. Minutes roading time in transportation =", round(MinTran, 0), "\n",
        "5. Minutes unknown =",  round(MinUnkn, 0), "\n",
        "6. Miles per hour = ", round(MPH, 1), "\n")
  }
}

MTGsub <- subset(MTGfile, fileDate >= 20120504 & fileDate <= 20120509)
calcMetrics(MTGsub, 1)

MTGsub <- subset(MTGfile, fileDate >= 20120516 & fileDate <= 20120604)
calcMetrics(MTGsub, 1)

MTGsub <- subset(MTGfile, fileDate >= 20120915 & fileDate <= 20121103)
calcMetrics(MTGsub, 1)

MTGsub <- subset(MTGfile, fileDate == 20120919)
calcMetrics(MTGsub, 1)

# try based on GPS data (not CAN data, which is often missing)

ShapeFileDim <- "PGFShapes.csv" # shape file dimensions
fieldData <- read.csv(paste("C:\\Data\\", ShapeFileDim, sep="")) # Field data frame
fieldData$Notes <- as.character(fieldData$Notes)

MTGfile$InField <- rep(0, length(MTGfile$Sample)) # assume not in a field
MTGfile$InField <- as.integer(MTGfile$InField) # make sure integer, not logical

for(i in 1:dim(fieldData)[1]) {
  MTGfile$InField[with(MTGfile, fieldData$x1[i] <= MG_Longitude & MG_Longitude <= fieldData$x2[i] & fieldData$y1[i] <= MG_Latitude & MG_Latitude <= fieldData$y2[i])] <- fieldData$Field[i]
}

table(MTGfile$InField)

MTGfile$State <- rep("Unknown", dim(MTGfile)[1]) # Initialize to "Unknown"

MTGfile <- within(MTGfile, {
  State[InField == 0] <- "Transport"
  State[(InField > 0) & (GroundSpeed <= 1)] <- "Idle"
  State[(InField > 0) & (GroundSpeed > 1)] <- "Working"
})

table(MTGfile$State)


MTGsub <- subset(MTGfile, fileDate >= 20120504 & fileDate <= 20120509)
calcMetrics(MTGsub, 2)

summary(MTGsub$GroundSpeed)
summary(MTGsub$GroundSpeed[MTGsub$State=="Working"])
table(MTGsub$State)
table(MTGsub$fileDate)
table(MTGsub$InField)
table(MTGfile$InField, MTGfile$fileDate)

MTGsub <- subset(MTGfile, fileDate >= 20120516 & fileDate <= 20120604)
calcMetrics(MTGsub, 2)

MTGsub <- subset(MTGfile, fileDate >= 20120915 & fileDate <= 20121103)
calcMetrics(MTGsub, 2)

MTGsub <- subset(MTGfile, fileDate == 20120919)
calcMetrics(MTGsub, 2)
