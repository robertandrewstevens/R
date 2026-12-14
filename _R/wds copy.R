setwd("~/Holland")

wds <- read.csv2("556F21E9000010007FEAE1E1E1355BA0_Data.csv", header = TRUE, sep = ";")
dim(wds)

context <- read.csv2("5579E879000010007FC0E1E1E1353318_Context.csv", header = TRUE, sep = ";")
dim(context)

context1 <- read.csv2("5579E879000010007FC0E1E1E1353318_Context - Copy.csv", 
                     header = FALSE, sep = ";", dec = ",", fill = TRUE, nrows = 1)
dim(context1)
context1

context2 <- read.csv2("5579E879000010007FC0E1E1E1353318_Context - Copy.csv", 
                      header = FALSE, sep = ";", dec = ",", fill = TRUE, skip = 1, nrows = 1)
dim(context2)
context2

readLines("5579E879000010007FC0E1E1E1353318_Context.csv")


library(XLConnect)
wb <- loadWorkbook("5579E879000010007FC0E1E1E1353318_Context.xlsx")
data.test <- readWorksheet(wb, sheet = 1)
str(data.test)

wb <- loadWorkbook("5579E879000010007FC0E1E1E1353318_Data.xlsx")
data.test <- readWorksheet(wb, sheet = 1)
str(data.test)


data.test$vtCOPBRLattitude <- data.test$vtCOPBRLattitude/100
data.test$vtCOPBRLongitude <- data.test$vtCOPBRLongitude/100
with(data.test, cbind(vtCOPBRLattitude, vtCOPBRLongitude))
with(data.test, sd(vtCOPBRLattitude))
with(data.test, sd(vtCOPBRLongitude))

options(digits = 14)
with(data.test, cbind(vtCOPBRLattitude, vtCOPBRLongitude))
# 7 decimal places for Lat/Lon