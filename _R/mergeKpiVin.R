# mergeKpiVin.R
# merge KPI, Session Log and Session Report files with VIN Table to add Customer and Combine ID
# by Robert A. Stevens, 9/14/14

# TODO
# 1. Update "copbrVinTable.csv" with new VINs as they are determined
# 2. See if this can be ported to or refactored in MongoDB js
# 3. See if this can be automatically run in batch mode at 6:00 AM each day (otherwise do manually at 6:30 AM)
# 4. Check that same sessions are in Session logs and Measure logs (KPI report) and search for missing data
# 5. Create Cell Data usage report with VIN, customer and combine #
# 6. Fix GPS dates in KPI Report - used R code to remove errors in the meantime

suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe

# change to JDTIC Data Server path
setwd("~/")

# change names of input files if they change
kpiRptFile <- "Aquent_KPIReport20140814.csv"
sessionLogFile <- "Aquent_session_logs_query20140814.csv"
sessionRptFile <- "Aquent_SessionReport20140814.csv"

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

dim(kpiTable) # 583 rows
dim(sessionRpt) # 683 rows

str(kpiTable)
str(sessionRpt)

kpiSession <- merge(kpiTable, sessionRpt, by = "SessionID", all = TRUE)
dim(kpiSession)
str(kpiSession)

write.csv(kpiSession, "kpiSessionComparison.csv", row.names = FALSE)

# There are 5 records in KPI Report that are not in Sessions Report
# There are 105 records in Sessions Report that are not in the KPI Report
# Need to so some database forensics to figure out why - any generalizations from the data?
# The StartTime, EndTime, and EpochCounts don't always match - why???
