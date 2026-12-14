# mergeSepHoursVinV1.0.R
# merge Separator Hours report with VIN table to add Customer and Combine ID number
# by Robert A. Stevens, 9/30/14

suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe

# change to JDTIC Data Server path
setwd("~/") # for running on default working directory on PC
#setwd("//FWAGNAS01-PHYS/JDTIC_Data/COPBR/MongoDB-Queries/KPIs") # recommended path for sharing code and files
#setwd("C:/Program Files/MongoDB 2.6 Standard/bin") # for running on PC when server is not available (e.g. at home)

# change names of input files if they change
sepRptFile <- "query_20140930_155439.csv"
vinFile <- "copbrVinTable.csv"  # Edit whenever a new VIN comes "online"

sepTable <- read.csv(sepRptFile, header = TRUE, as.is = TRUE) 
vinTable <- read.csv(vinFile, header = TRUE, as.is = TRUE)

str(sepTable)
str(vinTable)

sepVinTable <- merge(sepTable, vinTable, by.x = "NATIVE_PIN", by.y = "VIN", all = TRUE)

sepVinTable <- arrange(sepVinTable, Customer, Combine, LAST_TOTAL_SEPARATOR_HOURS)

write.csv(sepVinTable, "sepVinTable.csv", row.names = FALSE)
