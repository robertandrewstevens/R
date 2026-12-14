# process and analyze data received from Radius:  "0c892b76-3f4e-4d99-8f7c-7a2f8a0a406d - Backend.csv"

library(lubridate)
library(ggplot2)

# setwd("~/query data")
setwd("~/Documents")
Backend <- read.csv("0c892b76-3f4e-4d99-8f7c-7a2f8a0a406d - Backend.csv", header = TRUE, sep = ",")

str(Backend)
names(Backend)

# VIN
Count.VIN <- table(Backend$VIN)
cbind(Count.VIN)

# Session.ID
Count.Session.ID <- table(Backend$Session.ID)
cbind(Count.Session.ID)

# Client
Count.Client <- table(Backend$Client)
cbind(Count.Client)

# Farm
Count.Farm <- table(Backend$Farm)
cbind(Count.Farm)

# Field
Count.Field <- table(Backend$Field)
cbind(Count.Field)

# Crop                                 
Count.Crop <- table(Backend$Crop)
cbind(Count.Crop)
# should be "Wheat" - did the operator not updated the 2630?

# Operator
Count.Operator <- table(Backend$Operator)
cbind(Count.Operator)
# all "null" - should the operator indicate this on the 2630?

# Session.Start.DateTime
Count.Session.Start.DateTime <- table(Backend$Session.Start.DateTime)
cbind(Count.Session.Start.DateTime)

# Measurement.Captured.DateTime
Count.Measurement.Captured.DateTime <- table(Backend$Measurement.Captured.DateTime)
cbind(Count.Measurement.Captured.DateTime)
# these are very strange/unexpected - not 1 per second?

# Altitude
table(Backend$Altitude)
summary(Backend$Altitude)
stem(Backend$Altitude)
qplot(Altitude, data = Backend, geom="histogram", binwidth = 0.1)
# we receive 1 decimal place for Altitude - is that sufficient?

# Auger.State
Count.Auger.State <- table(Backend$Auger.State)
cbind(Count.Auger.State)

# Abs.Seperator.Loss.LH
table(Backend$Abs.Seperator.Loss.LH)

# Abs.Shoe.Loss.LH
table(Backend$Abs.Shoe.Loss.LH)

# Abs.Shoe.Loss.RH
table(Backend$Abs.Shoe.Loss.RH)

# Compas.Bearing
summary(Backend$Compas.Bearing)

# Door.State
Count.Door.State <- table(Backend$Door.State)
cbind(Count.Door.State)

# Cleaning.Fan.Speed
summary(Backend$Cleaning.Fan.Speed)

# Chopper.Speed
summary(Backend$Chopper.Speed)

# Crop.ID
Count.Crop.ID <- table(Backend$Crop.ID)
cbind(Count.Crop.ID)

# Crop.Moisture
summary(Backend$Crop.Moisture)

# CO2.Emmision
summary(Backend$CO2.Emmision)

# Chaffer.Setting
Count.Chaffer.Setting <- table(Backend$Chaffer.Setting)
cbind(Count.Chaffer.Setting)

# Combined.Shoe.Loss
summary(Backend$Combined.Shoe.Loss)

# Combined.Sep.Loss
summary(Backend$Combined.Sep.Loss)

# Engine.Hours
Count.Engine.Hours <- table(Backend$Engine.Hours)
cbind(Count.Engine.Hours)

# Engine.Power
summary(Backend$Engine.Power)

# Engine.Power.Eval
summary(Backend$Engine.Power.Eval)

# Engine.Speed
summary(Backend$Engine.Speed)

# Fuel.Consumption
summary(Backend$Fuel.Consumption)

# Fuel.Consumption.In.Harvest
summary(Backend$Fuel.Consumption.In.Harvest)

# Feeder.House.Reverse
Count.Feeder.House.Reverse <- table(Backend$Feeder.House.Reverse)
cbind(Count.Feeder.House.Reverse)

# Flex.Command
summary(Backend$Flex.Command)

# Field.Switch.State                 
Count.Field.Switch.State <- table(Backend$Field.Switch.State)
cbind(Count.Field.Switch.State)

# Field.Transport
Count.Field.Transport <- table(Backend$Field.Transport)
cbind(Count.Field.Transport)

# Field.Transportation.Efficiency
Count.Field.Transportation.Efficiency <- table(Backend$Field.Transportation.Efficiency)
cbind(Count.Field.Transportation.Efficiency)

# GPS.Day                              
Count.GPS.Day <- table(Backend$GPS.Day)
cbind(Count.GPS.Day)

# GPS.Hours
Count.GPS.Hours <- table(Backend$GPS.Hours)
cbind(Count.GPS.Hours)
plot(Backend$GPS.Hours, type = "l")

# GPS.Month
Count.GPS.Month <- table(Backend$GPS.Month)
cbind(Count.GPS.Month)

# GPS.Minutes                    
summary(Backend$GPS.Minutes)
table(Backend$GPS.Minutes)
plot(Backend$GPS.Minutes, type = "l")

# GPS.Seconds
summary(Backend$GPS.Seconds)
plot(Backend$GPS.Seconds, type = "l")

# GPS.Speed
summary(Backend$GPS.Speed)

# GPS.Year                             
Count.GPS.Year <- table(Backend$GPS.Year)
cbind(Count.GPS.Year)

# Grain.Tank.Fill.Level
summary(Backend$Grain.Tank.Fill.Level)

# Harvest.Fule.Efficiency
summary(Backend$Harvest.Fule.Efficiency)

# Header.Height.Position             
summary(Backend$Header.Height.Position)

# Harvest.Headland.Turn.Ratio
Count.Harvest.Headland.Turn.Ratio <- table(Backend$Harvest.Headland.Turn.Ratio)
cbind(Count.Harvest.Headland.Turn.Ratio)

# Harvest.State
Count.Harvest.State <- table(Backend$Harvest.State)
cbind(Count.Harvest.State)

# Header.Width.Installed            
Count.Header.Width.Installed <- table(Backend$Header.Width.Installed)
cbind(Count.Header.Width.Installed)

# Header.Width.Used
Count.Header.Width.Used <- table(Backend$Header.Width.Used)
cbind(Count.Header.Width.Used)

# Idle.Time
Count.Idle.Time <- table(Backend$Idle.Time)
cbind(Count.Idle.Time)

# Idle.Waiting.To.Unload            
Count.Idle.Waiting.To.Unload <- table(Backend$Idle.Waiting.To.Unload)
cbind(Count.Idle.Waiting.To.Unload)

# Lattitude
Count.Lattitude <- table(Backend$Lattitude)
cbind(Count.Lattitude)

# Longitude
Count.Longitude <- table(Backend$Longitude)
cbind(Count.Longitude)

# Mass.Flow                           
summary(Backend$Mass.Flow)

# Mass.Flow.Unit
Count.Mass.Flow.Unit <- table(Backend$Mass.Flow.Unit)
cbind(Count.Mass.Flow.Unit)

# Machine.State
Count.Machine.State <- table(Backend$Machine.State)
cbind(Count.Machine.State)

# Machien.State.Confidence - "Machien" should be "Machine"
Count.Machien.State.Confidence <- table(Backend$Machien.State.Confidence)
cbind(Count.Machien.State.Confidence)

# Particle.Emission
summary(Backend$Particle.Emission)

# Prodrive.Forward.Pressure
Count.Prodrive.Forward.Pressure <- table(Backend$Prodrive.Forward.Pressure)
cbind(Count.Prodrive.Forward.Pressure)

# Pitch.Level.0                     
summary(Backend$Pitch.Level.0)
Count.Pitch.Level.0 <- table(round(Backend$Pitch.Level.0, 0)) # round to 0 decimal places to reduce number of rows
cbind(Count.Pitch.Level.0)

# Pitch.Level.1
summary(Backend$Pitch.Level.1)

# PercentLoadat.Current.Speed
summary(Backend$PercentLoadat.Current.Speed)

# Propulsion.Power                
Count.Propulsion.Power <- table(Backend$Propulsion.Power)
cbind(Count.Propulsion.Power)

# Prodrive.Pump.Displacement
Count.Prodrive.Pump.Displacement <- table(Backend$Prodrive.Pump.Displacement)
cbind(Count.Prodrive.Pump.Displacement)

# Productivity
summary(Backend$Productivity)

# Prodrive.Reverse.Pressure
Count.Prodrive.Reverse.Pressure <- table(Backend$Prodrive.Reverse.Pressure)
cbind(Count.Prodrive.Reverse.Pressure)

# Productive.Time.Ratio
summary(Backend$Productive.Time.Ratio)
Count.Productive.Time.Ratio <- table(Backend$Productive.Time.Ratio)
cbind(Count.Productive.Time.Ratio)

# Prod.Yield.Eval
summary(Backend$Prod.Yield.Eval)

# Road.Transportation.Effieiency - "Effieiency" should be "Efficiency"
summary(Backend$Road.Transportation.Effieiency)

# Rotor.Drive.Pressure
summary(Backend$Rotor.Drive.Pressure)

# Rotor.Efficiency
summary(Backend$Rotor.Efficiency)

# Roll.Level.0
Count.Roll.Level.0 <- table(round(Backend$Roll.Level.0, 0)) # round to 0 decimal places to reduce number of rows
cbind(Count.Roll.Level.0)

# Roll.Level.1
summary(Backend$Roll.Level.1)

# Rotor.Speed
summary(Backend$Rotor.Speed)

# Relative.Sep.Loss                   
summary(Backend$Relative.Sep.Loss)

# Relative.Shoe.Loss
summary(Backend$Relative.Shoe.Loss)

# RTK.Active
Count.RTK.Active <- table(Backend$RTK.Active)
cbind(Count.RTK.Active)

# Seperator.Engaged
Count.Seperator.Engaged <- table(Backend$Seperator.Engaged)
cbind(Count.Seperator.Engaged)

# Seperator.Loss.Left.Strike.Count
summary(Backend$Seperator.Loss.Left.Strike.Count)

# SF1.Active
Count.SF1.Active <- table(Backend$SF1.Active)
cbind(Count.SF1.Active)

# SF2.Active
Count.SF2.Active <- table(Backend$SF2.Active)
cbind(Count.SF2.Active)

# Separator.Hours
Count.Separator.Hours <- table(Backend$Separator.Hours)
cbind(Count.Separator.Hours)

# Shoe.Loss.Distribution
summary(Backend$Shoe.Loss.Distribution)

# Shoe.Loss.Left.Strike.Count       
summary(Backend$Shoe.Loss.Left.Strike.Count)

# Shoe.Loss.Right.Strike.Count
summary(Backend$Shoe.Loss.Right.Strike.Count)

# Seives.Setting
Count.Seives.Setting <- table(Backend$Seives.Setting)
cbind(Count.Seives.Setting)

# Total.Abs.Loss
Count.Total.Abs.Loss <- table(Backend$Total.Abs.Loss)
cbind(Count.Total.Abs.Loss)

# Tailings.Long.Term
Count.Tailings.Long.Term <- table(Backend$Tailings.Long.Term)
cbind(Count.Tailings.Long.Term)

# Thressing.Clearance
Count.Thressing.Clearance <- table(Backend$Thressing.Clearance)
cbind(Count.Thressing.Clearance)

# Total.Sep.Loss
Count.Total.Sep.Loss <- table(Backend$Total.Sep.Loss)
cbind(Count.Total.Sep.Loss)

# Total.Shoe.Loss
Count.Total.Shoe.Loss <- table(Backend$Total.Shoe.Loss)
cbind(Count.Total.Shoe.Loss)

# Tailings.Short.Term
Count.Tailings.Short.Term <- table(Backend$Tailings.Short.Term)
cbind(Count.Tailings.Short.Term)

# Tailing.Volume                     
summary(Backend$Tailing.Volume)

# Unloading.Productivity.Drop
Count.Unloading.Productivity.Drop <- table(Backend$Unloading.Productivity.Drop)
cbind(Count.Unloading.Productivity.Drop)

# Unload.Ratio
Count.Unload.Ratio <- table(Backend$Unload.Ratio)
cbind(Count.Unload.Ratio)

# Vanes.State
Count.Vanes.State <- table(Backend$Vanes.State)
cbind(Count.Vanes.State)

# Wheel.Speed
summary(Backend$Wheel.Speed)

# Yield.Calibration.Factor
Count.Yield.Calibration.Factor <- table(Backend$Yield.Calibration.Factor)
cbind(Count.Yield.Calibration.Factor)

# Yield                      
summary(Backend$Yield)

# Epoch.Seq.Number
Backend$Epoch.Seq.Number
# This matches the number of rows, so, if there is one observation per second, then it seems to be the best time indicator

# Ack.Sent
Count.Ack.Sent <- table(Backend$Ack.Sent)
cbind(Count.Ack.Sent)

# Data.Epoch.Proto.Location
# URL for each Epoch (0-177)

# Alert1.Fullfilment
table(Backend$Alert1.Fullfilment)

# Alert1.Fired
table(Backend$Alert1.Fired)

# Alert2.Fullfilment
Count.Alert2.Fullfilment <- table(Backend$Alert2.Fullfilment)
cbind(Count.Alert2.Fullfilment)

# Alert2.Fired
Count.Alert2.Fired <- table(Backend$Alert2.Fired)
cbind(Count.Alert2.Fired)

# Alert3.Fullfilment
Count.Alert3.Fullfilment <- table(Backend$Alert3.Fullfilment)
cbind(Count.Alert3.Fullfilment)

# Alert3.Fired                  
Count.Alert3.Fired <- table(Backend$Alert3.Fired)
cbind(Count.Alert3.Fired)

# Alert4.Fullfilment
Count.Alert4.Fullfilment <- table(Backend$Alert4.Fullfilment)
cbind(Count.Alert4.Fullfilment)

# Alert4.Fired
Count.Alert4.Fired <- table(Backend$Alert4.Fired)
cbind(Count.Alert4.Fired)

# Alert5.Fullfilment         
Count.Alert5.Fullfilment <- table(Backend$Alert5.Fullfilment)
cbind(Count.Alert5.Fullfilment)

# Alert5.Fired
Count.Alert5.Fired <- table(Backend$Alert5.Fired)
cbind(Count.Alert5.Fired)

# Alert6.Fullfilment
Count.Alert6.Fullfilment <- table(Backend$Alert6.Fullfilment)
cbind(Count.Alert6.Fullfilment)

# Alert6.Fired             
Count.Alert6.Fired <- table(Backend$Alert6.Fired)
cbind(Count.Alert6.Fired)

# Logistics.Harvest.Headland.Turn.Ratio
Count.Logistics.Harvest.Headland.Turn.Ratio <- table(Backend$Logistics.Harvest.Headland.Turn.Ratio)
cbind(Count.Logistics.Harvest.Headland.Turn.Ratio)

# Logistics.Unload.Ratio
Count.Logistics.Unload.Ratio <- table(Backend$Logistics.Unload.Ratio)
cbind(Count.Logistics.Unload.Ratio)

# Logistics.Productive.Time.Ratio 
Count.Logistics.Productive.Time.Ratio  <- table(Backend$Logistics.Productive.Time.Ratio)
cbind(Count.Logistics.Productive.Time.Ratio)

# Logistics.Idle.Time
Count.Logistics.Idle.Time  <- table(Backend$Logistics.Idle.Time)
cbind(Count.Logistics.Idle.Time)

# Logistics.Idle.Waiting.To.Unload
Count.Logistics.Idle.Waiting.To.Unload  <- table(Backend$Logistics.Idle.Waiting.To.Unload)
cbind(Count.Logistics.Idle.Waiting.To.Unload)

# Logistics.Field.Transport          
Count.Logistics.Field.Transport <- table(Backend$Logistics.Field.Transport)
cbind(Count.Logistics.Field.Transport)

# Logistics.Overall
Count.Logistics.Overall <- table(Backend$Logistics.Overall)
cbind(Count.Logistics.Overall)

# Chunk.Seq.Number
# sequence of numbers from 0 to 177 (same as Epoch number - 1)



# TODO:  use a dataframe

Seconds <- floor(data$GPS.Seconds)
Seconds <- sprintf("%02d", Seconds)

Minutes <- data$GPS.Minutes
Minutes <- sprintf("%02d", Minutes)

Time <- paste(data$GPS.Hours, Minutes, Seconds, sep = ":")
Time <- strptime(Time, format = "%H:%M:%S")
Time <- substr(Time, 11, 19)

TotalMinutes <- as.numeric(tail(Time, n = 1) - head(Time, n = 1))
Records <- TotalMinutes*60 # No, records is used to calculate time, not the reverse

BeginTime <- head(Time, n = 1)
EndTime <- tail(Time, n = 1)

Date <- substr(data$Session.Start.DateTime, 1, 10)
Date <- strftime(Date, "%m/%d/%Y")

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
