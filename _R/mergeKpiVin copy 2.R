# mergeKpiVin.R
# merge KPI, Session Log and Session Report files with VIN Table to add Customer and Combine ID
# by Robert A. Stevens, 9/14/14

# errors when commas are used inside a field, e.g. Client = "Anders Farms, Inc" (4 records in KPI and Session files)
# so can we use another character than "," or strip them out?

# TODO
# 1. Update "copbrVinTable.csv" with new VINs as they are determined
# 2. See if this can be ported to or refactored in MongoDB js
# 3. See if this can be automatically run in batch mode at 6:00 AM each day (otherwise do manually at 6:30 AM)
# 4. Check that same sessions are in Session logs and Measure logs (KPI report) and search for missing data
# 5. Create Cell Data usage report with VIN, customer and combine #
# 6. Fix GPS dates in KPI Report - used R code to remove errors in the meantime
# 7. Eliminate unused reports (2nd Session and comparison)
# 8. Eliminate records with simulated VINs

suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe

# change to JDTIC Data Server path
#setwd("~/") # for running on default working directory on PC
#setwd("//FWAGNAS01-PHYS/JDTIC_Data/COPBR/MongoDB-Queries/KPIs")
setwd("C:/Program Files/MongoDB 2.6 Standard/bin")

# change names of input files if they change
kpiRptFile <- "Aquent_KPIReport20140826.csv"
sessionLogFile <- "Aquent_session_logs_query20140826.csv"
sessionRptFile <- "Aquent_SessionReport20140826.csv"

vinFile <- "copbrVinTable.csv"  # Edit whenever a new VIN comes "online"
vinTable <- read.csv(vinFile, header = TRUE, as.is = TRUE)

# Edit KPI Report csv file

kpiTable <- read.csv(kpiRptFile, header = TRUE, as.is = TRUE) 

kpiRptVin <- merge(vinTable, kpiTable, by.x = "VIN", by.y = "SerialNumber", all = TRUE)

# remove bad GPSDate values (need to fix in MongoDB js)
kpiRptVin$GPSDate[substr(kpiRptVin$GPSDate, 1, 4) != "2014"] <- "" 
  
kpiRptVin <- arrange(kpiRptVin, Customer, Combine, GPSDate)

drop <- c("MachineName", "WDS", "Asset", "Cell")
kpiRptVin <- kpiRptVin[, !(names(kpiRptVin) %in% drop)]

write.csv(kpiRptVin, "Aquent_KPIReportEdited.csv", row.names = FALSE)

# Edit Session Log csv file

sessionTable <- read.csv(sessionLogFile, header = TRUE, as.is = TRUE)

sessionLogVin <- merge(vinTable, sessionTable, by.x = "VIN", by.y = "SerialNumber", all = TRUE)
sessionLogVin <- arrange(sessionLogVin, Customer, Combine, Date)

sessionLogVin$Seconds <- sessionLogVin$DeltaTime/1000 # To compare Seconds to EpochCount (shows missing Epochs?)
sessionLogVin$Hours   <- sessionLogVin$Seconds/(60^2) # Calculate correct hours (not reported TotalHours)

# OPScore, GPScore, FEScore, PUScore, GLScore, and LOScore are all 0, need to fix in MongoDB - remove in the meantime

drop <- c("MachineName", "WDS", "Asset", "Cell", "CropYear", "DataSource", "OPScore", "GPScore", "FEScore", "PUScore", "GLScore", "LOScore", "DeltaTime", "TotalHours")
sessionLogVin <- sessionLogVin[, !(names(sessionLogVin) %in% drop)]

write.csv(sessionLogVin, "Aquent_session_logs_queryEdited.csv", row.names = FALSE)

# Edit Session Report csv file

sessionRpt <- read.csv(sessionRptFile, header = TRUE, as.is = TRUE)

sessionRptVin <- merge(vinTable, sessionTable, by.x = "VIN", by.y = "SerialNumber", all = TRUE)
sessionRptVin <- arrange(sessionRptVin, Customer, Combine, Date)

sessionRptVin$Seconds <- sessionRptVin$DeltaTime/1000 # To compare Seconds to EpochCount (shows missing Epochs?)
sessionRptVin$Hours   <- sessionRptVin$Seconds/(60^2) # Calculate correct hours (not reported TotalHours)

drop <- c("MachineName", "WDS", "Asset", "Cell", "CropYear", "DataSource", "OPScore", "GPScore", "FEScore", "PUScore", "GLScore", "LOScore", "DeltaTime", "TotalHours")
sessionRptVin <- sessionRptVin[, !(names(sessionRptVin) %in% drop)]

write.csv(sessionRptVin, "Aquent_SessionReportEdited.csv", row.names = FALSE)


# no apparent difference between "Aquent_session_logs_queryEdited.csv" and "Aquent_SessionReportEdited.csv"
# Why do we have both???


# compare sessions in KPI Report and Sessions Report

dim(kpiTable) # 690 rows
dim(sessionRpt) # 757 rows

str(kpiTable)
str(sessionRpt)

kpiSession <- merge(kpiTable, sessionRpt, by = "SessionID", all = TRUE)
dim(kpiSession) # 762
str(kpiSession)

write.csv(kpiSession, "kpiSessionComparison.csv", row.names = FALSE)


# make a consolidated report, joining both KPI and Session metrics then eliminate redundant ones

# make a single SerialNumber based on SerialNumber.y and SerialNumber.x
kpiSession$SerialNumber <- kpiSession$SerialNumber.y
kpiSession$SerialNumber[is.na(kpiSession$SerialNumber.y)] <- kpiSession$SerialNumber.x[is.na(kpiSession$SerialNumber.y)]
kpiSession[c("SerialNumber.x","SerialNumber.y")] <- list(NULL)
str(kpiSession)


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
write.csv(kpiSessionRpt, "KPIReportEdited.csv", row.names = FALSE)

