setwd("~/query data")
library(lubridate)
data <- read.csv("0c892b76-3f4e-4d99-8f7c-7a2f8a0a406d - Backend.csv", header = TRUE, sep = ",")

Sec <- floor(data$GPS.Seconds)
Secs <- sprintf("%02d", Sec)
Min <- data$GPS.Minutes
Minutes <- sprintf("%02d", Min)
time <- paste(data$GPS.Hours, Minutes, Secs, sep = ":")
time <- strptime(time, format = "%H:%M:%S")
Time <- substr(time, 11, 19)
TotalMinutes <- as.numeric(tail(time, n = 1) - head(time, n = 1))
Records <- TotalMinutes*60
BeginTime <- head(Time, n = 1)
EndTime <- tail(Time, n = 1)
date <- substr(data$Session.Start.DateTime, 1, 10)
Date <- strftime(date, "%m/%d/%Y")
Date <- Date
VIN <- data$VIN
SessionID <- data$Session.ID
Farm <- data$Farm
Crop <- data$Crop
Client <- data$Client
TotalTime <- "00:02:57"
Fuel <- data$Fuel.Consumption.In.Harvest
Speed <- data$GPS.Speed
Hours <- Records/3600

Summary <- data.frame(VIN, SessionID, Date, Farm, Crop, Records, BeginTime, EndTime, TotalTime, Hours, Client, Fuel, Speed)

write.csv(Summary, file = "SummaryV2.csv")
