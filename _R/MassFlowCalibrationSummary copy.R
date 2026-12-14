# MassFlowCalibrationSummary.R
# Robert A. Stevens
# 02/05/15

# TO DO:
# find ggplot example for economic indicator and recessions (shaded)???

library(ggplot2)     # Used for several of the plots
suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe
suppressWarnings(library(scales)) # for 'pretty_breaks' in ggplot/qplot
library(reshape2) # for melt command

setwd("~")

fileName <- "MassFlowCalibrationSummary.csv"
calData <- read.csv(fileName, header = TRUE, as.is = TRUE)
str(calData)

calData$Year  <- as.numeric(calData$Year)
calData$Month <- as.numeric(calData$Month)
calData$Day   <- as.numeric(calData$Day)
calData$Hour  <- as.numeric(calData$Hour)
calData$Min   <- as.numeric(calData$Min)
calData$Sec   <- as.numeric(calData$Sec)
str(calData)

table(calData$Year)  # one value = 2048
table(calData$Month) # one value = 0
table(calData$Day)   # one value = 64
table(calData$Hour)  # looks OK
table(calData$Min)   # looks OK
table(calData$Sec)   # lots of fractional values:  X.25, X.5, X.75 (why?  59.50 or 59.75 -> 0 and increment Min?)

calData$Year <- ifelse(calData$Year == 2014, calData$Year, NA)
table(calData$Year)

calData$Month <- ifelse(calData$Month %in% 1:12, calData$Month, NA)
table(calData$Month)

calData$Day <- ifelse(calData$Day %in% 1:31, calData$Day, NA)
table(calData$Day)

calData$Sec <- trunc(calData$Sec) # might have to add logic to increment Min, Hour, Day if encounter 59.X and round up
table(calData$Sec)

# create DateTime (see QA reports - GPS Date & Time)

calData$Date <- with(calData, paste(Year, Month, Day, sep = "-"))
table(calData$Date)
calData$Date <- ifelse(calData$Date == "NA-NA-NA", NA, calData$Date)
table(calData$Date)

calData$Time <- with(calData, paste(Hour, Min, Sec, sep = ":"))
table(calData$Time)
calData$Time <- ifelse(calData$Time == "NA:NA:NA", NA, calData$Time)
table(calData$Time)

calData$DateTime <- with(calData, paste(Date, Time))
head(calData$DateTime)
calData$DateTime <- with(calData, as.POSIXct(strptime(calData$DateTime, "%Y-%m-%d %H:%M:%S")))
head(calData$DateTime)

calData <- arrange(calData, Customer, Machine, DateTime) # Sort Customer, Machine, and DateTime

qplot(DateTime, Default, data = calData)
qplot(DateTime, New, data = calData)
qplot(DateTime, Prev, data = calData)

# need to stretch out:  group by a variable (months) and then use a grid to fill out page row-by-row

qplot(DateTime, Default, data = calData) +
  scale_x_datetime() +
  facet_wrap(~ Month) 

qplot(DateTime, Default, data = calData[!is.na(calData$Month), ]) +
  scale_x_datetime() +
  facet_wrap(~ Month) 

calData <- calData[!is.na(calData$Month), ]

qplot(DateTime, Default, data = calData[calData$Month != 6, ]) +
  scale_x_datetime() +
  facet_wrap(~ Month, ncol = 1, scales = "free_x")

qplot(DateTime, Default, data = calData[calData$Month != 6, ]) +
  scale_x_datetime() +
  facet_wrap(~ Month, ncol = 1, scales = "free_x") +
  theme(strip.background = element_blank(), strip.text = element_blank())

qplot(DateTime, New, data = calData[calData$Month != 6, ]) +
  scale_x_datetime() +
  facet_wrap(~ Month, ncol = 1, scales = "free_x") +
  theme(strip.background = element_blank(), strip.text = element_blank())

qplot(DateTime, Prev, data = calData[calData$Month != 6, ]) +
  scale_x_datetime() +
  facet_wrap(~ Month, ncol = 1, scales = "free_x") +
  theme(strip.background = element_blank(), strip.text = element_blank())

qplot(DateTime, Default + New + Prev, data = calData[calData$Month != 6, ]) +
  scale_x_datetime() +
  facet_wrap(~ Month, ncol = 1, scales = "free_x") +
  theme(strip.background = element_blank(), strip.text = element_blank())

table(calData$Machine)

qplot(DateTime, Default + New + Prev, data = calData[calData$Machine == "Ag Navigator #1", ]) +
  scale_x_datetime() 
  #facet_wrap(~ Month, ncol = 1, scales = "free_x") +
  #theme(strip.background = element_blank(), strip.text = element_blank())

# figure out how to "stack" Default, New & Prev (find code that does that) - then color code

plotData <- calData[ , c("Machine", "Default", "New", "Prev", "DateTime")]

meltData <- melt(plotData, id = c("Machine", "DateTime"))

str(meltData)

combines <- unique(meltData$Machine) 
ggplot(meltData[meltData$Machine == combines[1], ], aes(x = DateTime, y = value, color = variable, group = variable)) +
  geom_point() +
  scale_x_datetime() +
  labs(title = combines[1], x = "Date and Time", y = "Yield Calibration Factor") +
  theme_bw()
  
