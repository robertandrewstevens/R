# NoNameWDS.R
# Robert A. Stevens
# 03/12/15
# Purpose:  ID combine for WDS "No_Name_WDS_Serial_283"

# this one is giving errors, so copied data to PC
#setwd("//f34etic/COPBR$/+COPBR_2014_customer_data+/R4_customer_data_2014/No_Name_WDS_Serial_283/corrected_CSVs")
setwd("~/No_Name_WDS_Serial_283/corrected_CSVs")

fileList <- list.files(pattern = "*.csv") # just to check that in correct directory and there are not stray CSV files
length(fileList)

# start with 1 file then scale up
fileList[1]
fileData <- read.csv(fileList[1], header = TRUE, as.is = TRUE)
str(fileData)
with(fileData, table(SessionID)) # 1 value
with(fileData, table(VIN)) # All NA
with(fileData, table(Client)) # All "Mark Smith"
with(fileData, table(Farm))  # All "Tribune"
with(fileData, table(Field))  # All "12"
with(fileData, table(CropType))  # All "26"
with(fileData, table(dtHarvMonCropID))  # "27"

fileList[1085]
fileData <- read.csv(fileList[1085], header = TRUE, as.is = TRUE)
with(fileData, table(SessionID)) # 1 value
with(fileData, table(VIN)) # All NA
with(fileData, table(Client)) # All "Stock Family Farms"
with(fileData, table(Farm))  # All "Justin Stock"
with(fileData, table(Field))  # All "Nor_ Grove South"
with(fileData, table(CropType))  # All "173"
with(fileData, table(dtHarvMonCropID))  # "4"
