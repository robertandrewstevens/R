# COPBRIntegTest.R
# Edit COPBRIntegTest.csv to make it easier to review
# by Robert A. Stevens, 10/10/14

# TODO
# 1. tbd

suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe

# change to JDTIC Data Server path
setwd("~/") # for running on default working directory on PC
#setwd("//FWAGNAS01-PHYS/JDTIC_Data/COPBR/MongoDB-Queries/KPIs") # recommended path for sharing code and files
#setwd("C:/Program Files/MongoDB 2.6 Standard/bin") # for running on PC when server is not available (e.g. at home)

# change names of input files if they change
dataFile <- "COPBRIntegTest.csv"
vinFile <- "copbrVinTable.csv"  # Edit whenever a new VIN comes "online"

dataTable <- read.csv(dataFile, header = TRUE, as.is = TRUE) 
str(dataTable)
head(dataTable)

dataTable[1, "timeInfo"]
dataTable$dateTime <- substring(dataTable$timeInfo, 27, 49)
head(dataTable$dateTime)
dataTable$date <- substring(dataTable$dateTime, 1, 10)
head(dataTable$date)
dataTable$time <- substring(dataTable$dateTime, 12, 19)
head(dataTable$time)

str(dataTable)

sessionRpt <- read.csv(sessionRptFile, header = TRUE, as.is = TRUE)
vinTable <- read.csv(vinFile, header = TRUE, as.is = TRUE)

kpiSession <- merge(kpiTable, sessionRpt, by = "SessionID", all = TRUE)

# make a consolidated report, joining both KPI and Session metrics then eliminate redundant ones

# make a single SerialNumber based on SerialNumber.y and SerialNumber.x
kpiSession$SerialNumber <- kpiSession$SerialNumber.y
kpiSession$SerialNumber[is.na(kpiSession$SerialNumber.y)] <- kpiSession$SerialNumber.x[is.na(kpiSession$SerialNumber.y)]
kpiSession[c("SerialNumber.x","SerialNumber.y")] <- list(NULL)

kpiSessionRpt <- merge(vinTable, kpiSession, by.x = "VIN", by = "SerialNumber", all = TRUE)

# Remove extra variables from VIN table (used in other reports)
kpiSessionRpt[c("MachineName", "WDS","Asset", "Cell")] <- list(NULL)

# Consolidate and remove redundant variables

kpiSessionRpt$Date <- kpiSessionRpt$Date.y
kpiSessionRpt$Date[is.na(kpiSessionRpt$Date.y)] <- kpiSessionRpt$Date.x[is.na(kpiSessionRpt$Date.y)]
kpiSessionRpt[c("Date.x","Date.y")] <- list(NULL)

# remove bad GPSDate values (need to fix in MongoDB js)
kpiSessionRpt$GPSDate[substr(kpiSessionRpt$GPSDate, 1, 4) != "2014"] <- "" 

kpiSessionRpt$Client <- kpiSessionRpt$Client.y
kpiSessionRpt$Client[is.na(kpiSessionRpt$Client.y)] <- kpiSessionRpt$Client.x[is.na(kpiSessionRpt$Client.y)]
kpiSessionRpt[c("Client.x","Client.y")] <- list(NULL)

kpiSessionRpt$Operator <- kpiSessionRpt$Operator.y
kpiSessionRpt$Operator[is.na(kpiSessionRpt$Operator.y)] <- kpiSessionRpt$Operator.x[is.na(kpiSessionRpt$Operator.y)]
kpiSessionRpt[c("Operator.x","Operator.y")] <- list(NULL)

kpiSessionRpt$Farm <- kpiSessionRpt$Farm.y
kpiSessionRpt$Farm[is.na(kpiSessionRpt$Farm.y)] <- kpiSessionRpt$Farm.x[is.na(kpiSessionRpt$Farm.y)]
kpiSessionRpt[c("Farm.x","Farm.y")] <- list(NULL)

kpiSessionRpt$Farm <- kpiSessionRpt$Farm.y
kpiSessionRpt$Farm[is.na(kpiSessionRpt$Farm.y)] <- kpiSessionRpt$Farm.x[is.na(kpiSessionRpt$Farm.y)]
kpiSessionRpt[c("Farm.x","Farm.y")] <- list(NULL)

kpiSessionRpt$Field <- kpiSessionRpt$Field.y
kpiSessionRpt$Field[is.na(kpiSessionRpt$Field.y)] <- kpiSessionRpt$Field.x[is.na(kpiSessionRpt$Field.y)]
kpiSessionRpt[c("Field.x","Field.y")] <- list(NULL)

kpiSessionRpt$Crop <- kpiSessionRpt$Crop.y
kpiSessionRpt$Crop[is.na(kpiSessionRpt$Crop.y)] <- kpiSessionRpt$Crop.x[is.na(kpiSessionRpt$Crop.y)]
kpiSessionRpt[c("Crop.x","Crop.y")] <- list(NULL)
kpiSessionRpt[c("CropID.x","CropID.y", "CropYear", "DataSource", "Organization")] <- list(NULL)
kpiSessionRpt[c("OPScore", "GPScore", "FEScore", "PUScore", "GLScore", "LOScore", "TotalHours")] <- list(NULL)

kpiSessionRpt$Seconds.Session <- kpiSessionRpt$DeltaTime/1000 # To compare Seconds to EpochCount (shows missing Epochs?)
kpiSessionRpt$Hours.Session   <- kpiSessionRpt$Seconds.Session/(60^2) # Calculate correct hours (not reported TotalHours)
kpiSessionRpt[c("DeltaTime")] <- list(NULL)

kpiSessionRpt$StartTime.Measure <- kpiSessionRpt$StartTime.x
kpiSessionRpt$StartTime.Session <- kpiSessionRpt$StartTime.y
kpiSessionRpt[c("StartTime.x", "StartTime.y")] <- list(NULL)

kpiSessionRpt$EndTime.Measure <- kpiSessionRpt$EndTime.x
kpiSessionRpt$EndTime.Session <- kpiSessionRpt$EndTime.y
kpiSessionRpt[c("EndTime.x", "EndTime.y")] <- list(NULL)

kpiSessionRpt$Epochs.Measure <- kpiSessionRpt$EpochCount.x
kpiSessionRpt$Epochs.Session <- kpiSessionRpt$EpochCount.y
kpiSessionRpt[c("EpochCount.x", "EpochCount.y")] <- list(NULL)

kpiSessionRpt <- arrange(kpiSessionRpt, Customer, Combine, Date)

# remove simulated data:  records with VIN equal to 
# 1H0S690ESIMDTESTF
# 1H0S690SLD0755401
# DV1S680SIMULATOR1
# DV1S690HISTTESTR1
# DV1S690SIMULATOR1
# MJDSimulatorTestData
# XXXS680WDS514XXXX
# XXXS690XXXXXXDEMO

kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "1H0S690ESIMDTESTF", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "1H0S690SLD0755401", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "DV1S680SIMULATOR1", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "DV1S690HISTTESTR1", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "DV1S690SIMULATOR1", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "MJDSimulatorTestData", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "XXXS680WDS514XXXX", ]
kpiSessionRpt <- kpiSessionRpt[kpiSessionRpt$VIN != "XXXS690XXXXXXDEMO", ]

write.csv(kpiSessionRpt, "KPIReportEdited.csv", row.names = FALSE)
