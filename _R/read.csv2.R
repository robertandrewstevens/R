setwd("//164.121.118.2/IntelligentCombine/HA/WDS/2015_08_11_Hoffman_Field_Trouble/GermanCSVs")

fileName <- "55ACABEB00001000402AE1E1E13F5E30_Context.csv"
fileData <- read.csv2(fileName, header = TRUE, as.is = TRUE) 
str(fileData)

fileName <- "55ACABEB00001000402AE1E1E13F5E30_Data.csv"
fileData <- read.csv2(fileName, header = TRUE, as.is = TRUE, fileEncoding="UTF-16LE") 
str(fileData)


fileData <- read.csv2(fileName, header = TRUE, as.is = TRUE, sep = ";", dec = ",") 
str(fileData)

fileData <- read.csv2(fileName, header = TRUE, as.is = TRUE, encoding = "UTF-8") 
str(fileData)

fileData <- read.table(fileName, header = TRUE, as.is = TRUE, sep = ";", dec = ",",  fileEncoding="latin1") 
str(fileData)


fileData <- read.table(fileName, header = TRUE, sep = ";") 
str(fileData)

fileData <- read.table(fileName, header = FALSE, sep = ";") 
str(fileData)
fileData

fileData <- read.table(fileName, header = FALSE, fill=TRUE, colClasses='character', sep = ";") 
str(fileData)
fileData


fileData <- read.table(fileName, header = TRUE, sep = ";", dec = ",") 
str(fileData)

scan(fileName)
readLines(fileName, encoding = "latin1")
readLines(fileName, encoding = "UTF-8")
