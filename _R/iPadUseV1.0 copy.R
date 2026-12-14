# iPadUse.R
# Add VIN, Customer and Combine ID to Cell Data report 
# by Robert A. Stevens, 9/14/14, modified 9/25/14

# "iPadPhoneNumbers.csv" = list of iPad cell phone numbers associated with project
# "July2014WirelessSummaryforRobertStevens.csv" = Usage report from MindWireless
# "copbrVinTable.csv" = Table of VINs, Customers, Combines and Cell

# TODO
# 1. Read July AND August (and succeeding months) and make a column for each in the same report
#    (avoid manual Excel copy-and-paste operations)
# 2. Set to automatically process all input files and generate one ouptut file


suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe

# change to JDTIC Data Server path
#setwd("~/") # for running on default working directory on PC
setwd("//FWAGNAS01-PHYS/JDTIC_Data/COPBR/MongoDB-Queries/KPIs")

vinFile <- "copbrVinTable.csv"  # Edit whenever a new VIN comes "online"
iPadFile <- "iPadPhoneNumbers.csv"
#useFile <- "July2014WirelessSummaryforRobertStevens.csv"
useFile <- "August2014WirelessSummaryforRobertStevens.csv"

vinTable <- read.csv(vinFile, header = TRUE, as.is = TRUE)
iPadTable <- read.csv(iPadFile, header = TRUE, as.is = TRUE)
useTable <- read.csv(useFile, header = TRUE, as.is = TRUE)

str(vinTable)
str(iPadTable)
str(useTable)

# Edit the cell phone numbers so they have the same format
vinTable$Cell <- gsub("1-309-", "309-", vinTable$Cell)
useTable$Line.Number <- gsub("\\(309\\) ", "309-", useTable$Line.Number)

str(vinTable)
str(iPadTable)
str(useTable)

# work with valid iPad numbers (not cell phone numbers)

table(useTable$Device.Model)
#validCell <- useTable[useTable$Device.Model == "A1475 iPad Air", ]
validCell <- useTable[useTable$Device.Model == "Apple A1475 iPad Air", ]
validCell
str(validCell)

# add VIN, Customer and Combine ID and then remove unneeded variables

cellRpt <- merge(vinTable, validCell, by.x = "Cell", by.y = "Line.Number", all = TRUE)
cellRpt <- arrange(cellRpt, Customer, Combine)
drop <- c("MachineName", "WDS", "Asset", "Barcode", "Carrier", "Device.Model", "Contract", "Total", "Voice", "Text")
cellRpt <- cellRpt[, !(names(cellRpt) %in% drop)]
cellRpt

write.csv(cellRpt, "cellRpt.csv", row.names = FALSE)
