# process and analyze data received from Radius:  "0c892b76-3f4e-4d99-8f7c-7a2f8a0a406d - Backend.csv"

library(lubridate)

# setwd("~/query data")
setwd("~/Documents")
Backend <- read.csv("0c892b76-3f4e-4d99-8f7c-7a2f8a0a406d - Backend.csv", header = TRUE, sep = ",")

# VIN
Count.VIN <- table(Backend$VIN)
cbind(Count.VIN)
VIN <- as.vector(Backend$VIN[1])
VIN

# Session.ID
Count.Session.ID <- table(Backend$Session.ID)
cbind(Count.Session.ID)
SessionID <- as.vector(Backend$Session.ID[1])
SessionID 

# Client
Count.Client <- table(Backend$Client)
cbind(Count.Client)
Client <- as.vector(Backend$Client[1])
Client

# Farm
Count.Farm <- table(Backend$Farm)
cbind(Count.Farm)
Farm <- as.vector(Backend$Farm[1])
Farm

# Field
Count.Field <- table(Backend$Field)
cbind(Count.Field)
Field <- as.vector(Backend$Field[1])
Field

# Crop                                 
Count.Crop <- table(Backend$Crop)
cbind(Count.Crop)
Crop <- as.vector(Backend$Crop[1])
Crop
# should be "Wheat" - did the operator not update the 2630?

# Session.Start.DateTime
Count.Session.Start.DateTime <- table(Backend$Session.Start.DateTime)
cbind(Count.Session.Start.DateTime)

Start.DateTime <- as.vector(Backend$Session.Start.DateTime[1])
Start.DateTime
Start.Date <- substr(Start.DateTime, 1, 10)
Start.Date
Start.Time <- substr(Start.DateTime, 12, 19)
Start.Time
BeginTime <- paste(Start.Date, Start.Time)
BeginTime

# Measurement.Captured.DateTime
Count.Measurement.Captured.DateTime <- table(Backend$Measurement.Captured.DateTime)
cbind(Count.Measurement.Captured.DateTime)
# these are very strange/unexpected - not 1 per second?

# Crop.ID
Count.Crop.ID <- table(Backend$Crop.ID)
cbind(Count.Crop.ID)

# Fuel.Consumption
summary(Backend$Fuel.Consumption)

# GPS.Hours
Count.GPS.Hours <- table(Backend$GPS.Hours)
cbind(Count.GPS.Hours)
plot(Backend$GPS.Hours, type = "l")

# GPS.Minutes                    
summary(Backend$GPS.Minutes)
table(Backend$GPS.Minutes)
plot(Backend$GPS.Minutes, type = "l")

# GPS.Seconds
summary(Backend$GPS.Seconds)
plot(Backend$GPS.Seconds, type = "l")

# GPS.Speed
summary(Backend$GPS.Speed)

# Epoch.Seq.Number
Backend$Epoch.Seq.Number
# This matches the number of rows, so, if there is one observation per second, then it seems to be the best time indicator

Records <- length(Backend$Epoch.Seq.Number)
Records
Hours <- Records/(60^2)
Hours

Stop.DateTime <- as.vector(Backend$Measurement.Captured.DateTime[Records])
Stop.DateTime
Stop.Date <- substr(Stop.DateTime, 1, 10)
Stop.Date
Stop.Time <- substr(Stop.DateTime, 12, 19)
Stop.Time
EndTime <- paste(Stop.Date, Stop.Time)
EndTime

TotalTime <- difftime(EndTime, BeginTime)
TotalTime

Date <- Start.Date
Date

Fuel <- sum(Backend$Fuel.Consumption/(60^2))
Fuel

Distance <- sum(Backend$GPS.Speed/(60^2))
Distance

Summary <- data.frame(SessionID,
                      Date,
                      VIN,
                      Client,
                      Farm,
                      Field,
                      Crop, 
                      Records, 
                      BeginTime, 
                      EndTime, 
                      TotalTime, 
                      Hours,
                      Distance,
                      Fuel)

Summary

write.csv(Summary, file = "SummaryV2.csv")

# TODO:  use a dataframe
