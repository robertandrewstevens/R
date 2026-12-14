# fleetVerifyV5.1.R
# Robert A. Stevens
# 04/01/15
# Purpose:  Verify Hadoop Fleet Productivity and Financial opportunity report calculations 

# Revisions:
# 1. Refactored so don't need to cacluate by a fixed number of Units - made it variable with 'summaryBy'
# 2. Changed fieldAvgOpt from 3.5 to 2.0 l/km
# 3. Removed "magic numbers":  constants within formulas
# 4. Added code for crop families
# 5. Make 'look up table' for rated and max Power (not a constant to change anymore)

# TO DO:
# 1. Test with Premier Corn (3 combines) - make sure values match
# 2. Test with Querfurt Wheat (?) (2 combines) - make sure values match - change fuel cost for EU/R2
# 3. Fix "red" values from DP's screen shot
# 4. Fix "yellow" values from DP's screen shot
# 5. Fix "blue" values from DP's screen shot
# 6. Recalculate remaining Optimum values
# 7. Align with ISE on filtering and determine "best" critera
#    by comparing with & without to see what's included vs. excluted

library(RODBC)
library(doBy)

# Constants found in Excel spreadsheet formulas
potentialPro <- 77.8  # Potential Productivity (tn/hr) - Given?  Where does this come from?
fuelEconOpt  <- 0.91  # Optimal Fuel economy - Given?  Where does this come from?
fieldAvgOpt  <- 2.0   # Optimal field average (l/km) - was 3.5, but recalculated from all 2014 data
roadAvgOpt   <- 1.6   # Optimal road average (l/km) - Given?  Where does this come from?
idleOptimal  <- 0.25  # used for Optimal delta Idle (l) - Given?  Where does this come from?
avgLph       <- 48.59 # Avg l/hr, Note: Unit 2 14Nov
minSepHr     <- 1     # minimum Separator Hours to use in calculations 
minDist      <- 8     # minimum Distance (km) to use in calculations:  1 hr x 5 mph x 1.6 km/mi = 8 km
sph          <- 60^2  # Seconds Per Hour
opf          <- 14    # Optimal Power Factor - where does 14 come from?

# Cost Estimates:
sepDph  <- 500 # Separator Dollars per Hour  ($/hr)
engDph  <- 500 # Engine    Dollars per Hour  ($/hr)
fuelDpl <- 1.0 # Fuel      Dollars per Liter ($/l) - for US/R4
#fuelDpl <- 1.5 # Fuel      Dollars per Liter ($/l) - for EU/R2

# Read merged data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# select Premier combines
allData <- sqlQuery(conn, "SELECT *
                            FROM wds_full_processed_output
                            WHERE serialnumber = '1H0S680SJD0765799' OR
                                  serialnumber = '1H0S680SAD0765810' OR
                                  serialnumber = '1H0S680SKD0765767' OR
                                  serialnumber = '1H0S680SHD0755913'", believeNRows = FALSE)

# create a working copy, so don't need to keep rereading from database
fileData <- allData # select whenever need to restart with original data
dim(fileData)

# define 5 crop families
Barley   <- c(2, 43, 44, 45)    	
Canola	 <- c(3, 17, 37, 38)			
Corn	   <- c(4, 41)					
Soybeans <- c(23)						
Wheat	   <- c(26, 27, 28, 29, 30, 31, 32)

fileData$crop <- rep(NA, length(fileData$hmcid))
fileData$crop[fileData$hmcid %in% Barley  ] <- "Barley"
fileData$crop[fileData$hmcid %in% Canola  ] <- "Canola"
fileData$crop[fileData$hmcid %in% Corn    ] <- "Corn"
fileData$crop[fileData$hmcid %in% Soybeans] <- "Soybeans"
fileData$crop[fileData$hmcid %in% Wheat   ] <- "Wheat"

# select crop family to check in report
fileData <- subset(fileData, crop == "Corn")
dim(fileData)

# Rate Power "look up table"
#fileData$model <- with(fileData, substr(serialnumber, 4, 7))
#fileData$ratedPower <- rep(0, length(fileData$model))
#fileData$ratedPower[fileData$model == "S670"] <- 292
#fileData$ratedPower[fileData$model == "S680"] <- 353
#fileData$ratedPower[fileData$model == "S690"] <- 405
#fileData$maxPower <- rep(0, length(fileData$model))
#fileData$maxPower[fileData$model == "S670"] <- 317
#fileData$maxPower[fileData$model == "S680"] <- 390
#fileData$maxPower[fileData$model == "S690"] <- 442
model <- unique(with(fileData, substr(serialnumber, 4, 7)))
model 
ratedPower <- c(0)
ratedPower[model == "S670"] <- 292
ratedPower[model == "S680"] <- 353
ratedPower[model == "S690"] <- 405
ratedPower
maxPower <- c(0)
maxPower[model == "S670"] <- 317
maxPower[model == "S680"] <- 390
maxPower[model == "S690"] <- 442
maxPower

makeMetrics <- function(rawData) {
  
  # Metrics calculated from raw data
  Metrics <- data.frame(
    
    Distance45 = with(rawData, sum(gpssp[ms == 4]/sph, na.rm = TRUE) + sum(gpssp[ms == 5]/sph, na.rm = TRUE)),
    Distance6  = with(rawData, sum(gpssp[ms == 6]/sph, na.rm = TRUE)),
    Distance7  = with(rawData, sum(gpssp[ms == 7]/sph, na.rm = TRUE)),
    Distance8  = with(rawData, sum(gpssp[ms == 8]/sph, na.rm = TRUE)),
    
    Time1 = with(rawData, sum(ms == 1, na.rm = TRUE)),
    Time2 = with(rawData, sum(ms == 2, na.rm = TRUE)),
    Time3 = with(rawData, sum(ms == 3, na.rm = TRUE)),
    Time4 = with(rawData, sum(ms == 4, na.rm = TRUE)),
    Time5 = with(rawData, sum(ms == 5, na.rm = TRUE)),
    Time6 = with(rawData, sum(ms == 6, na.rm = TRUE)),
    Time7 = with(rawData, sum(ms == 7, na.rm = TRUE)),
    Time8 = with(rawData, sum(ms == 8, na.rm = TRUE)),
    Time0 = with(rawData, sum(ms == 0, na.rm = TRUE)),
    
    Grain = with(rawData, sum(pro/sph, na.rm = TRUE)),
    
    Feed4 = with(rawData, mean(pro[ms == 4], na.rm = TRUE)),
    Feed5 = with(rawData, mean(pro[ms == 5], na.rm = TRUE)),
    
    FuelGrain = with(rawData, sum(fc/sph, na.rm = TRUE)/sum(pro/sph, na.rm = TRUE)),
    
    Fuel7  = with(rawData, sum(fc[ms == 7]/sph, na.rm = TRUE)/sum(gpssp[ms == 7]/sph, na.rm = TRUE)),
    Fuel8  = with(rawData, sum(fc[ms == 8]/sph, na.rm = TRUE)/sum(gpssp[ms == 8]/sph, na.rm = TRUE)),
    
    Fuel1 = with(rawData, sum(fc[ms == 1]/sph, na.rm = TRUE)),
    Fuel2 = with(rawData, sum(fc[ms == 2]/sph, na.rm = TRUE)),
    Fuel3 = with(rawData, sum(fc[ms == 3]/sph, na.rm = TRUE)),

    Power4 = with(rawData, mean(ep[ms == 4], na.rm = TRUE)),
    Power5 = with(rawData, mean(ep[ms == 5], na.rm = TRUE)),
    
    sepHours = with(rawData, sum(se, na.rm = TRUE)/sph)
  )
  
  # Metrics calculated from other metrics
  Metrics <- within(Metrics, {
    Time     <- Time1 + Time2 + Time3 + Time4 + Time5 + Time6 + Time7 + Time8 + Time0
    Distance <- Distance45 + Distance6 + Distance7 + Distance8
    PRate4   <- Power4/Feed4
    PRate5   <- Power5/Feed5 
    PDist45  <- Distance45/Distance
    PDist6   <- Distance6/Distance
    PDist7   <- Distance7/Distance
    PDist8   <- Distance8/Distance
    PTime1   <- Time1/Time
    PTime2   <- Time2/Time
    PTime3   <- Time3/Time
    PTime4	 <- Time4/Time
    PTime5	 <- Time5/Time
    PTime6	 <- Time6/Time
    PTime7	 <- Time7/Time
    PTime8	 <- Time8/Time
    TPime0	 <- Time0/Time
    Fuel12   <- Fuel1 + Fuel2
  })
  Metrics
}

fileData$Date <- with(fileData, paste(gpsy, gpsm, gpsd, sep = "-"))
# fix dates (as.Date) so 2014-7-8 -> 2014-07-08
fileData$Date <- as.Date(fileData$Date, "%Y-%m-%d")

makerpt <- function(rawData) {
  fileDates <- sort(unique(rawData$Date))
  for (i in 1:length(fileDates)) {
    Metrics <- makeMetrics(rawData[rawData$Date == fileDates[i], ])
    Metrics$Date <- fileDates[i]
    if (i == 1) rpt <- Metrics
    else rpt<- rbind(rpt, Metrics)
  }
  rpt
}

combineMetrics1 <- makerpt(fileData[fileData$serialnumber == '1H0S680SJD0765799', ])
combineMetrics2 <- makerpt(fileData[fileData$serialnumber == '1H0S680SAD0765810', ])
combineMetrics3 <- makerpt(fileData[fileData$serialnumber == '1H0S680SKD0765767', ])
combineMetrics4 <- makerpt(fileData[fileData$serialnumber == '1H0S680SHD0755913', ])

# Verify Fleet Productivity report

combineMetrics1$Unit <- 1
combineMetrics2$Unit <- 2
combineMetrics3$Unit <- 3
combineMetrics4$Unit <- 4

rptData <- rbind(combineMetrics1, combineMetrics2, combineMetrics3, combineMetrics4)

rptData[mapply(is.infinite, rptData)] # check for "Inf" values
rptData[mapply(is.infinite, rptData)] <- NA # replace any "Inf" values with "NA"

dim(rptData) # 101 records
rptData2 <- subset(rptData, sepHours >= minSepHr & Distance >= minDist) # now use the same subset for all calcs!
dim(rptData2) # 87 records

# Calculate required sums and averages

rptidle    <- summaryBy(Time1 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptwaiting <- summaryBy(Time2 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptstation <- summaryBy(Time3 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptTimeSum <- summaryBy(Time  ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptTimeavg  <- summaryBy(Time  ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
engHpd      <- mean(rptTimeavg/sph, na.rm = TRUE) # Average engine hrs/day

rptGrainSum <- summaryBy(Grain ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptFuel12avg <- summaryBy(Fuel12 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptFuel12sum <- summaryBy(Fuel12 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptPTime3avg   <- summaryBy(PTime3 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPTime4avg   <- summaryBy(PTime4 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPTime5avg   <- summaryBy(PTime5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]

rptPTime345avg <- 100*(rptPTime3avg + rptPTime4avg + rptPTime5avg)

rptsumField <- summaryBy(Distance7 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptsumRoad  <- summaryBy(Distance8 ~ Unit, data = rptData2, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

# 1. File "Premier_data_summary_2013.xlsx"
# Tab "evaluation w.r.t. best operator"
# Grain Productivity Table - calculated from raw data (CSV files)

# Eliminate?
#gnpTable <- data.frame(
#  grain = rptGrainSum,
#  time  = rptTimeSum,
#  prod  = rptPTime345avg,
#  power = rptPower5avg
#)

# Eliminate?
#gnpTable$avgTime <- with(gnpTable, (time*prod/100)/sph)
#gnpTable$avgProd <- with(gnpTable, grain/avgTime)

#gnpTable$maxPowP <- 100*gnpTable$power/maxPower # % max Power
#gnpTable$optPowM <- 100 - gnpTable$maxPowP # Opportunity (% Power to Max)
#gnpTable$OptPowR <- 100 - 14 - gnpTable$maxPowP # Opportunity (% Power to Rated) - where does 14 come from?
#maxOptPowR <- max(gnpTable$OptPowR)

# 2. File "Performance Financial Opportunity Example.xlsx"

# Tab "Performance Opportunity Space"

# Performance Metric Summary - 2013 Premier Farms

# Faster Grain out of the field

# Grain Productivity (Tn/hr)
#gnpWorst <- min(rptFeed5min, na.rm = TRUE)
#gnpLag   <- min(gnpTable$avgProd, na.rm = TRUE)    
#gnpLead  <- max(gnpTable$avgProd, na.rm = TRUE) 
#gnpBest  <- max(rptFeed5max     , na.rm = TRUE)
#gnpOpt   <- NA # ((maxOptPowR/100) + 1) * gnpLead  # 77.80 (G22)

gnpWorst <- min(summaryBy(Feed5 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
gnpLag   <- min(summaryBy(Feed5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])    
gnpLead  <- max(summaryBy(Feed5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])    
gnpBest  <- max(summaryBy(Feed5 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2])
gnpOpt   <- NA # TBD

# Power efficiency (% Power)
#preWorst <- 100*min(rptPower5minPer, na.rm = TRUE) 
#preLag   <- 100*min(rptPower5avgPer, na.rm = TRUE)  
#preLead  <- 100*max(rptPower5avgPer, na.rm = TRUE) 
#preBest  <- 100*max(rptPower5maxPer, na.rm = TRUE)

preWorst <- min(summaryBy(Power5 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2])
preLag   <- min(summaryBy(Power5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])  
preLead  <- max(summaryBy(Power5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
preBest  <- max(summaryBy(Power5 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 

# report as percent of rated Power
preWorst <- 100*preWorst/ratedPower
preLag   <- 100*preLag  /ratedPower
preLead  <- 100*preLead /ratedPower
preBest  <- 100*preBest /ratedPower 
preOpt   <- 100 # always 100%

# Harvest spec. power (Kw/tn/hr)
#hspWorst <- max(rptPRate5max, na.rm = TRUE)
#hspLag   <- max(rptPRate5avg, na.rm = TRUE) 
#hspLead  <- min(rptPRate5avg, na.rm = TRUE) 
#hspBest  <- min(rptPRate5min, na.rm = TRUE) 

hspWorst <- max(summaryBy(PRate5 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2])
hspLag   <- max(summaryBy(PRate5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
hspLead  <- min(summaryBy(PRate5 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
hspBest  <- min(summaryBy(PRate5 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
hspOpt   <- NA # TBD

# Higher Quality of Job Done

# Harvest fuel efficiency (l/Tn)
#hfeWorst <-  max(rptFuelGrainmax, na.rm = TRUE) 
#hfeLag   <-  max(rptFuelGrainavg, na.rm = TRUE) 
#hfeLead  <-  min(rptFuelGrainavg, na.rm = TRUE) 
#hfeBest  <-  min(rptFuelGrainmin, na.rm = TRUE) 
#hfeOpt   <-  NA # 0.91 (I29, I30, I31) - given?

hfeWorst <-  max(summaryBy(FuelGrain ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
hfeLag   <-  max(summaryBy(FuelGrain ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
hfeLead  <-  min(summaryBy(FuelGrain ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
hfeBest  <-  min(summaryBy(FuelGrain ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
hfeOpt   <-  NA # TBD

# Field Transport Eff (l/km)
#fteWorst <- max(rptFuel7max, na.rm = TRUE)
#fteLag   <- max(rptFuel7avg, na.rm = TRUE) 
#fteLead  <- min(rptFuel7avg, na.rm = TRUE) 
#fteBest  <- min(rptFuel7min, na.rm = TRUE) 
#fteOpt   <- NA # 3.50 (K37, K38, K39) - given?

fteWorst <- max(summaryBy(Fuel7 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2])
fteLag   <- max(summaryBy(Fuel7 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
fteLead  <- min(summaryBy(Fuel7 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])  
fteBest  <- min(summaryBy(Fuel7 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
fteOpt   <- 2.0 # 5th percentile LCB - used in Financial report (was 3.5)

# Road Transport Eff (l/km)
#rteWorst <- max(rptFuel8max, na.rm = TRUE) 
#rteLag   <- max(rptFuel8avg, na.rm = TRUE) 
#rteLead  <- min(rptFuel8avg, na.rm = TRUE)  
#rteBest  <- min(rptFuel8min, na.rm = TRUE)  
#rteOpt   <- NA # rteBest = 1.60 (L37, L38, L39) - Equal to rteBest? No - TBD

rteWorst <- max(summaryBy(Fuel8 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
rteLag   <- max(summaryBy(Fuel8 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
rteLead  <- min(summaryBy(Fuel8 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])  
rteBest  <- min(summaryBy(Fuel8 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
rteOpt   <- 0 # always 0?  Must be less than Best?

# Grain saving ability - TBD
gsaWorst <- NA
gsaLag   <- NA
gsaLead  <- NA
gsaBest  <- NA
gsaOpt   <- NA

# Grain quality level	- TBD
gqlWorst <- NA
gqlLag   <- NA
gqlLead  <- NA
gqlBest  <- NA
gqlOpt   <- NA

# Minimize Unproductive fuel

# Idle time (l/day)
#idtFuelWorst <- NA
#idtFuelLag   <- max(rptFuel12avg, na.rm = TRUE) 
#idtFuelLead  <- min(rptFuel12avg, na.rm = TRUE) 
#idtFuelBest  <- NA
#idtFuelOpt   <- (idtTimeOpt /idtTimeLag ) * idtFuelLag # calculated below after all other metrics
#idtFuelOpt   <- NA # (idtTimeOpt /idtTimeLag ) * idtFuelLag 

idtFuelWorst <- max(summaryBy(Fuel1 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
idtFuelLag   <- max(summaryBy(Fuel1 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
idtFuelLead  <- min(summaryBy(Fuel1 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
idtFuelBest  <- min(summaryBy(Fuel1 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
idtFuelOpt   <- 0 # always 0?  Must be less than Best?

# Waiting to unload (l/day)
#iwuFuelWorst <- NA
#iwuFuelLag   <- (iwuTimeLag /idtTimeLag )*idtFuelLag  # calculated below after all other metrics
#iwuFuelLag   <- (iwuTimeLag /idtTimeLag )*idtFuelLag  
#iwuFuelLead  <- (iwuTimeLead/idtTimeLead)*idtFuelLead # calculated below after all other metrics
#iwuFuelLead  <- (iwuTimeLead/idtTimeLead)*idtFuelLead 
#iwuFuelBest  <- NA
#iwuFuelOpt   <- NA # 0.00

iwuFuelWorst <- max(summaryBy(Fuel2 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
iwuFuelLag   <- max(summaryBy(Fuel2 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
iwuFuelLead  <- min(summaryBy(Fuel2 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
iwuFuelBest  <- min(summaryBy(Fuel2 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
iwuFuelOpt   <- 0 # always 0?  Must be less than Best?

# Unloading while stationary (l/day)
#sulFuelWorst <- NA
#sulFuelLag   <- NA
#sulFuelLead  <- NA
#sulFuelBest  <- NA
#sulFuelOpt   <- NA # 0.00

sulFuelWorst <- max(summaryBy(Fuel3 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
sulFuelLag   <- max(summaryBy(Fuel3 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
sulFuelLead  <- min(summaryBy(Fuel3 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
sulFuelBest  <- min(summaryBy(Fuel3 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2]) 
sulFuelOpt   <- 0 # always 0?  Must be less than Best?

# Minimize Unproductive time

# Idle time (hrs)
#idtTimeWorst <- NA
#idtTimeLag   <- max(rptTime1avg, na.rm = TRUE) 
#idtTimeLead  <- min(rptTime1avg, na.rm = TRUE) 
#idtTimeBest  <- NA
#idtTimeOpt   <- NA # 0.05 * engHpd (I13) - where does 0.05 come from?  5% is the best case?  No - TBD

idtTimeWorst <- max(summaryBy(Time1 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2]) 
idtTimeLag   <- max(summaryBy(Time1 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
idtTimeLead  <- min(summaryBy(Time1 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
idtTimeBest  <- min(summaryBy(Time1 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2])

idtTimeWorst <- idtTimeWorst/sph
idtTimeLag   <- idtTimeLag  /sph 
idtTimeLead  <- idtTimeLead /sph
idtTimeBest  <- idtTimeBest /sph
idtTimeOpt   <- 0 # always 0?  Must be less than Best?

# Waiting to unload (hrs)
#iwuTimeWorst <- NA
#iwuTimeLag   <- max(rptTime2avg, na.rm = TRUE) 
#iwuTimeLead  <- min(rptTime2avg, na.rm = TRUE) 
#iwuTimeBest  <- NA
#iwuTimeOpt   <- NA # 0.00

iwuTimeWorst <- max(summaryBy(Time2 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2])
iwuTimeLag   <- max(summaryBy(Time2 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
iwuTimeLead  <- min(summaryBy(Time2 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]) 
iwuTimeBest  <- min(summaryBy(Time2 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2])

iwuTimeWorst <- iwuTimeWorst/sph
iwuTimeLag   <- iwuTimeLag  /sph
iwuTimeLead  <- iwuTimeLead /sph
iwuTimeBest  <- iwuTimeBest /sph
iwuTimeOpt   <- 0 # always 0?  Must be less than Best?

# Unloading while stationary (hrs)
#sulTimeWorst <- NA
#sulTimeLag   <- max(rptTime3avg, na.rm = TRUE)
#sulTimeLead  <- min(rptTime3avg, na.rm = TRUE)
#sulTimeBest  <- NA
#sulTimeOpt   <- NA # 0.00

sulTimeWorst <- max(summaryBy(Time3 ~ Unit, data = rptData2, FUN = function(x) {max (x, na.rm = TRUE)})[ , 2])
sulTimeLag   <- max(summaryBy(Time3 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
sulTimeLead  <- min(summaryBy(Time3 ~ Unit, data = rptData2, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2])
sulTimeBest  <- min(summaryBy(Time3 ~ Unit, data = rptData2, FUN = function(x) {min (x, na.rm = TRUE)})[ , 2])

sulTimeWorst <- sulTimeWorst/sph
sulTimeLag   <- sulTimeLag  /sph
sulTimeLead  <- sulTimeLead /sph
sulTimeBest  <- sulTimeBest /sph
sulTimeOpt   <- 0 # always 0?  Must be less than Best?

# Make summary table (sumTable)

catCol <- c(
  "Job Speed  ", 
  "Job Speed  ", 
  "Job Speed  ", 
  "Job Quality", 
  "Job Quality", 
  "Job Quality", 
  "Job Quality", 
  "Job Quality",
  "Job Fuel   ", 
  "Job Fuel   ", 
  "Job Fuel   ", 
  "Job Time   ",  
  "Job Time   ", 
  "Job Time   ")

metricCol <- c(
  "Grain productivity        ", 
  "Power efficiency          ", 
  "Harvest spec. power       ", 
  "Harvest fuel efficiency   ", 
  "Field Transport Eff       ", 
  "Road Transport Eff        ", 
  "Grain saving ability      ", 
  "Grain quality level       ",
  "Idle time                 ", 
  "Waiting to unload         ", 
  "Unloading while stationary", 
  "Idle time                 ", 
  "Waiting to unload         ",
  "Unloading while stationary")

sumTable <- data.frame(
  Category = catCol,
  Metric = metricCol,
  Worst.Day 
  = c(gnpWorst, preWorst    , hspWorst    , hfeWorst    , fteWorst    , rteWorst    , gsaWorst    , 
      gqlWorst, idtFuelWorst, iwuFuelWorst, sulFuelWorst, idtTimeWorst, iwuTimeWorst, sulTimeWorst),
  Lagging.Avg 
  = c(gnpLag  , preLag      , hspLag      , hfeLag      , fteLag      , rteLag      , gsaLag      , 
      gqlLag  , idtFuelLag  , iwuFuelLag  , sulFuelLag  , idtTimeLag  , iwuTimeLag  , sulTimeLag  ),
  Leading.Avg 
  = c(gnpLead , preLead     , hspLead     , hfeLead     , fteLead     , rteLead     , gsaLead     , 
      gqlLead , idtFuelLead , iwuFuelLead , sulFuelLead , idtTimeLead , iwuTimeLead , sulTimeLead),
  Best.Day 
  = c(gnpBest , preBest     , hspBest     , hfeBest     , fteBest     , rteBest     , gsaBest     , 
      gqlBest , idtFuelBest , iwuFuelBest , sulFuelBest , idtTimeBest , iwuTimeBest , sulTimeBest),
  Optimum
  = c(gnpOpt  , preOpt      , hspOpt      , hfeOpt      , fteOpt      , rteOpt      , gsaOpt      , 
      gqlOpt  , idtFuelOpt  , iwuFuelOpt  , sulFuelOpt  , idtTimeOpt  , iwuTimeOpt  , sulTimeOpt   )
)

print(sumTable, digits = 3)


# Verify Fleet Cost report

# Read and process data that was used for the calculations (Premier 2013 - 3 combines)

# 1. File "Premier_data_summary_2013.xlsx"

# Tab "evaluation w.r.t. best operator"

# Time Opportunity match Leading

# Grain Productivity Table - calculated from raw data (CSV files)

gpTable <- data.frame(
  grain = rptGrainSum,
  time  = rptTimeSum,
  prod  = rptPTime345avg,
  power = rptPower5avg,
  fuel  = rptFuelGrainavg
)

gpTable$avgTime <- with(gpTable, (time*prod/100)/sph)
gpTable$avgProd <- with(gpTable, grain/avgTime)
gpTable$maxProd <- max(gpTable$avgProd, na.rm = TRUE)
gpTable$gnpSave <- with(gpTable, ifelse(avgProd == maxProd, NA, avgTime - grain/maxProd))
gpTable$maxPowP <- 100*gpTable$power/maxPower # % max Power
gpTable$optPowM <- 100 - gpTable$maxPowP # Opportunity (% Power to Max)
gpTable$OptPowR <- 100 - opf - gpTable$maxPowP # Opportunity (% Power to Rated) 
gpTable$minOptR <- min(gpTable$OptPowR, na.rm = TRUE)
gpTable$potProd <- with(gpTable, ifelse(OptPowR == minOptR, avgProd, ((OptPowR - minOptR)/100 + 1)*avgProd))
gpTable$pruSave <- with(gpTable, avgTime - grain/potProd)
gpTable$dProd   <- with(gpTable, avgTime - grain/potentialPro) # delta Tn/hr (%)
gpTable$minFuel <- min(gpTable$fuel, na.rm = TRUE) # min Season Average Fuel economy
gpTable$fuelPot <- with(gpTable, ifelse(fuel == minFuel, 0, (fuel - minFuel)*grain)) # fuel saving potential (l)
gpTable$fuelOpt <- with(gpTable, (fuel - fuelEconOpt)*grain) # Optimal fuel saving potential (l)

gnpTimeLml <- sum(gpTable$gnpSave, na.rm = TRUE) # (G9) Grain productivity, Time Opportunity, match Leading (C51)
pruTimeLml <- sum(gpTable$pruSave, na.rm = TRUE) # (J9) Power utilization , Time Opportunity, match Leading (C52)

# Idle Time table - given in Excel - calculated from raw data (CSV files)
# These are also in the "fdiTable" - so don't need this one (or remove from the other and reference this table) 

itTable <- data.frame(
  waiting = rptwaiting,
  station = rptstation
)

itTable$minWait  <- min(itTable$waiting, na.rm = TRUE)
itTable$dWait    <- with(itTable, ifelse(waiting == minWait, NA, (waiting - minWait)/sph))
itTable$minStat  <- min(itTable$station, na.rm = TRUE)
itTable$dStat    <- with(itTable, ifelse(station == minStat, NA, (station - minStat)/sph))
itTable$dWaitOpt <- itTable$waiting/sph
itTable$dStatOpt <- itTable$station/sph

iwuTimeLml <- sum(itTable$dWait, na.rm = TRUE) # (D16)  Idle wating to UL , Time Opportunity, match Leading (C53)
sulTimeLml <- sum(itTable$dStat, na.rm = TRUE) # (F16)  Stationary UL     , Time Opportunity, match Leading (C54)

# Time Opportunity Optimal

# All match optimal (Time Savings) Table

gnpTimeOpt <- sum(gpTable$dProd   , na.rm = TRUE) # (H24)  Grain productivity, Time Opportunity, Optimal (D51)
pruTimeOpt <- 0.0                                 # (   )  Power utilization , Time Opportunity, Optimal (D52) - why 0?
iwuTimeOpt <- sum(itTable$dWaitOpt, na.rm = TRUE) # (G16)  Idle wating to UL , Time Opportunity, Optimal (D53)
sulTimeOpt <- sum(itTable$dStatOpt, na.rm = TRUE) # (H16)  Stationary UL     , Time Opportunity, Optimal (D54)

# Fuel Opportunity match Leading

# Liters/Tn Grain Table

hfeFuelLml <- sum(gpTable$fuelPot, na.rm = TRUE) # (H32)  Harvest fuel efficiency, Fuel Opportunity, match Leading (C59)

# Field Transport Efficiency Table - calculated from raw data

transTable <- data.frame(
  fieldAvg = rptFuel7avg,
  roadAvg  = rptFuel8avg,
  sumField = rptsumField,
  sumRoad  = rptsumRoad
)

transTable$minField <- min(transTable$fieldAvg, na.rm = TRUE)
transTable$dField   <- with(transTable, ifelse(fieldAvg == minField, NA, fieldAvg - minField)) # delta(best) field
transTable$fieldSav <- with(transTable, dField * sumField) # savings potential field (l)
transTable$fieldOpt <- with(transTable, sumField*(fieldAvg - fieldAvgOpt)) # Optimal savings potential field (l)

transTable$minRoad <- min(transTable$roadAvg, na.rm = TRUE)
transTable$dRoad   <- with(transTable, ifelse(roadAvg == minRoad, NA, roadAvg - minRoad)) # delta(best) road
transTable$roadSav <- with(transTable, dRoad*sumRoad) # savings potential road (l)
transTable$roadOpt <- with(transTable, sumRoad*(roadAvg - roadAvgOpt)) # Optimal savings potential road (l)

# Fuel during idle Table + Idle waiting to UL Table + Stationary UL Table - calculated from raw data (CSV files)

fdiTable <- data.frame(
  fuel = rptFuel12sum,
  idle = rptidle,
  iwul = rptwaiting,
  stat = rptstation
)

fdiTable$minFuel    <- min(fdiTable$fuel, na.rm = TRUE)
fdiTable$dIdle      <- with(fdiTable, ifelse(fuel == minFuel, NA, fuel - minFuel)) # Lag = Lead, delta Idle (l)
fdiTable$dIdleOpt   <- idleOptimal*fdiTable$minFuel  # Optimal, delta Idle (l)
fdiTable$iwulOpt    <- with(fdiTable, fuel*iwul/idle) # Idle wating to UL Optimal (l)
fdiTable$miniwulOpt <- min(fdiTable$iwulOp, na.rm = TRUEt)
fdiTable$iwulLL     <- with(fdiTable, ifelse(iwulOpt == miniwulOpt, NA, iwulOpt - miniwulOpt)) # Lag = Lead, delta Idle (l)
fdiTable$sulFuel    <- fdiTable$stat*avgLph/sph # Stationary UL fuel (l)
fdiTable$minsulFuel <- min(fdiTable$sulFuel, na.rm = TRUE)
fdiTable$sulLL      <- with(fdiTable, ifelse(sulFuel == minsulFuel, NA, sulFuel - minsulFuel)) # Stationary UL Lag = Lead (l)

fteFuelLml <- sum(transTable$fieldSav, na.rm = TRUE) # (I40)  Field Transport Eff    , Fuel Opportunity, match Leading (C60)
rteFuelLml <- sum(transTable$roadSav , na.rm = TRUE) # (J40)  Road Transport Eff     , Fuel Opportunity, match Leading (C61)
idtFuelLml <- sum(fdiTable$dIdle     , na.rm = TRUE) # (E46)  Idle time              , Fuel Opportunity, match Leading (C62)
iwuFuelLml <- sum(fdiTable$iwulLL    , na.rm = TRUE) # (F53)  Idle waiting to unload , Fuel Opportunity, match Leading (C63)
sulFuelLml <- sum(fdiTable$sulLL     , na.rm = TRUE) # (E59)  Stationary UL          , Fuel Opportunity, match Leading (C64)

# Fuel Opportunity Optimal
hfeFuelOpt <- sum(gpTable$fuelOpt    , na.rm = TRUE) # (J32)  Harvest fuel efficiency, Fuel Opportunity, Optimal (D59)
fteFuelOpt <- sum(transTable$fieldOpt, na.rm = TRUE) # (M40)  Field Transport Eff    , Fuel Opportunity, Optimal (D60)
rteFuelOpt <- sum(transTable$roadOpt , na.rm = TRUE) # (N40)  Road Transport Eff     , Fuel Opportunity, Optimal (D61)
idtFuelOpt <- sum(fdiTable$dIdleOpt  , na.rm = TRUE) # (F46)  Idle time              , Fuel Opportunity, Optimal (D62)
iwuFuelOpt <- sum(fdiTable$iwulOpt   , na.rm = TRUE) # (G53)  Idle waiting to unload , Fuel Opportunity, Optimal (D63)
sulFuelOpt <- sum(fdiTable$sulFuel   , na.rm = TRUE) # (F59)  Stationary UL          , Fuel Opportunity, Optimal (D64)

# 2. "Performance Financial Opportunity Example.xlsx"

# Tab "Financial Opportunity Space"

# Column C
# Total Time Opportunity, match Leading (C55)
totTimeLml <- gnpTimeLml + pruTimeLml + iwuTimeLml + sulTimeLml
# Total Fuel Cost Opportunity, match Leading (C65)
totFuelLml <- hfeFuelLml + fteFuelLml + rteFuelLml + idtFuelLml + iwuFuelLml + sulFuelLml

# Column D
# Total Time Opportunity, Optimal (D55)
totTimeOpt <- gnpTimeOpt + pruTimeOpt + iwuTimeOpt + sulTimeOpt
# Total Fuel Cost Opportunity, Optimal (D65)
totFuelOpt <- hfeFuelOpt + fteFuelOpt + rteFuelOpt + idtFuelOpt + iwuFuelOpt + sulFuelOpt

# Column E
# Time Cost Lag match Leading
gnpTimeCostLml <- sepDph * gnpTimeLml # Grain productivity, Time Cost Opportunity, Lag match Leading (E51)
pruTimeCostLml <- sepDph * pruTimeLml # Power utilization , Time Cost Opportunity, Lag match Leading (E52)
iwuTimeCostLml <- engDph * iwuTimeLml # Idle wating to UL , Time Cost Opportunity, Lag match Leading (E53)
sulTimeCostLml <- engDph * sulTimeLml # Stationary UL     , Time Cost Opportunity, Lag match Leading (E54)

# Total Time Cost Opportunity, Lag match Leading (E55)
totTimeCostLml <- gnpTimeCostLml + pruTimeCostLml + iwuTimeCostLml + sulTimeCostLml

# Fuel Cost Lag match Leading
hfeFuelCostLml <- fuelDpl * hfeFuelLml # Harvest fuel efficiency, Fuel Cost Opportunity, Lag match Leading (E59)
fteFuelCostLml <- fuelDpl * fteFuelLml # Field Transport Eff    , Fuel Cost Opportunity, Lag match Leading (E60)
rteFuelCostLml <- fuelDpl * rteFuelLml # Road Transport Eff     , Fuel Cost Opportunity, Lag match Leading (E61)
idtFuelCostLml <- fuelDpl * idtFuelLml # Idle time              , Fuel Cost Opportunity, Lag match Leading (E62)
iwuFuelCostLml <- fuelDpl * iwuFuelLml # Idle waiting to unload , Fuel Cost Opportunity, Lag match Leading (E63)
sulFuelCostLml <- fuelDpl * sulFuelLml # Stationary UL          , Fuel Cost Opportunity, Lag match Leading (E64)

# Total Fuel Cost Opportunity, Lag match Leading (E65)
totFuelCostLml <- hfeFuelCostLml + fteFuelCostLml + rteFuelCostLml + idtFuelCostLml + iwuFuelCostLml + sulFuelCostLml

# Cost Opportunity, Lag match Leading, Totals (E67)
totCostLml <- totTimeCostLml + totFuelCostLml 

# Column F
# Time Cost Opportunity
gnpTimeCostOpt <- sepDph * gnpTimeOpt # Grain productivity, Time Cost Opportunity, Optimal (F51)
pruTimeCostOpt <- sepDph * pruTimeOpt # Power utilization , Time Cost Opportunity, Optimal (F52)
iwuTimeCostOpt <- engDph * iwuTimeOpt # Idle wating to UL , Time Cost Opportunity, Optimal (F53)
sulTimeCostOpt <- engDph * sulTimeOpt # Stationary UL     , Time Cost Opportunity, Optimal (F54)

# Total Time Cost Opportunity, Optimal (F55)
totTimeCostOpt <- gnpTimeCostOpt + pruTimeCostOpt + iwuTimeCostOpt + sulTimeCostOpt

# Fuel Cost Opportunity
hfeFuelCostOpt <- fuelDpl*hfeFuelOpt # Harvest fuel efficiency, Fuel Cost Opportunity, Optimal (F59)
fteFuelCostOpt <- fuelDpl*fteFuelOpt # Field Transport Eff    , Fuel Cost Opportunity, Optimal (F60)
rteFuelCostOpt <- fuelDpl*rteFuelOpt # Road Transport Eff     , Fuel Cost Opportunity, Optimal (F61)
idtFuelCostOpt <- fuelDpl*idtFuelOpt # Idle time              , Fuel Cost Opportunity, Optimal (F62)
iwuFuelCostOpt <- fuelDpl*iwuFuelOpt # Idle waiting to unload , Fuel Cost Opportunity, Optimal (F63)
sulFuelCostOpt <- fuelDpl*sulFuelOpt # Stationary UL          , Fuel Cost Opportunity, Optimal (F64)

# Total Fuel Cost Opportunity, Optimal (F65)
totFuelCostOpt <- hfeFuelCostOpt + fteFuelCostOpt + rteFuelCostOpt + idtFuelCostOpt + iwuFuelCostOpt + sulFuelCostOpt
# Cost Opportunity, Optimal, Totals (F67)
totCostOpt <- totTimeCostOpt + totFuelCostOpt

# Make tables to display results:  Table 1, Table 2, summary

# Time Opportunity (hr), Cost Opportunity ($)

catCol <- c(
  "Grain productivity", 
  "Power utilization ", 
  "Idle wating to UL ", 
  "Stationary UL     ", 
  "Totals")
  
data.frame(
  Category = catCol,
  Time.match.Leading 
  = c(gnpTimeLml, pruTimeLml, iwuTimeLml, sulTimeLml, totTimeLml),
  Time.Optimal 
  = c(gnpTimeOpt, pruTimeOpt, iwuTimeOpt, sulTimeOpt, totTimeOpt),
  Cost.match.Leading 
  = c(gnpTimeCostLml, pruTimeCostLml, iwuTimeCostLml, sulTimeCostLml, totTimeCostLml),
  Cost.Optimal 
  = c(gnpTimeCostOpt, pruTimeCostOpt, iwuTimeCostOpt, sulTimeCostOpt, totTimeCostOpt)
)

# Fuel Opportunity (l), Cost Opportunity ($)

catCol <- c(
  "Harvest fuel efficiency", 
  "Field Transport Eff    ", 
  "Road Transport Eff     ", 
  "Idle time              ", 
  "Idle waiting to unload ", 
  "Stationary UL          ", 
  "Totals")

data.frame(
  Category = catCol,
  Fuel.match.Leading 
  = c(hfeFuelLml, fteFuelLml, rteFuelLml, idtFuelLml, iwuFuelLml, sulFuelLml, totFuelLml),
  Fuel.Optimal 
  = c(hfeFuelOpt, fteFuelOpt, rteFuelOpt, idtFuelOpt, iwuFuelOpt, sulFuelOpt, totFuelOpt),
  Cost.match.Leading 
  = c(hfeFuelCostLml, fteFuelCostLml, rteFuelCostLml, idtFuelCostLml, iwuFuelCostLml, sulFuelCostLml, totFuelCostLml),
  Cost.Optimal 
  = c(hfeFuelCostOpt, fteFuelCostOpt, rteFuelCostOpt, idtFuelCostOpt, iwuFuelCostOpt, sulFuelCostOpt, totFuelCostOpt)
)

# Totals

data.frame(
  Cost.match.Leading = totCostLml, 
  Cost.Optimal = totCostOpt,
  row.names = c("Total")
)


# confirm values in report - with and without filters

# Commands to explore data for filter thresholds
#qplot(Feed5, data = rptData, binwidth = 1) + facet_wrap(~Unit)
#qplot(sepHours, Feed5, data = rptData) + facet_wrap(~Unit)
qplot(Distance, Feed5, data = rptData) + facet_wrap(~Unit)
qplot(Distance, Feed5, data = rptData2) + facet_wrap(~Unit)
qplot(sepHours, Feed5, data = rptData2) + facet_wrap(~Unit)
qplot(sepHours, Distance, data = rptData, color = as.factor(Unit))
qplot(sepHours, Distance, data = rptData2, color = as.factor(Unit))

rptData$Date <- as.Date(rptData$Date, "%Y-%m-%d")
rptData2$Date <- as.Date(rptData2$Date, "%Y-%m-%d")

rptData$Unit <- as.factor(rptData$Unit)
rptData2$Unit <- as.factor(rptData2$Unit)

qplot(Date, Feed5, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Feed5, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = gnpWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = gnpLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = gnpLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = gnpBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Grain Productivity with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")
  
qplot(Date, 100*Power5/ratedPower, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, 100*Power5/ratedPower, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = preWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = preLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = preLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = preBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Power Efficiency with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")


qplot(Date, PRate5, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, PRate5, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = hspWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = hspLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = hspLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = hspBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Harvest spec. power with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, FuelGrain, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, FuelGrain, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = hfeWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = hfeLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = hfeLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = hfeBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Harvest fuel efficiency with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, Fuel7, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Fuel7, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = fteWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = fteLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = fteLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = fteBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Field Transport efficiency with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, Fuel1, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Fuel1, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = idtFuelWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtFuelLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtFuelLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtFuelBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Idle time Fuel with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, Fuel2, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Fuel2, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = iwuFuelWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuFuelLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuFuelLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuFuelBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Waiting to unload Fuel with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, Fuel3, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Fuel3, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = sulFuelWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulFuelLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulFuelLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulFuelBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Unloading while stationary Fuel with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")


qplot(Date, Time1/sph, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Time1/sph, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = idtTimeWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtTimeLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtTimeLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = idtTimeBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Idle time with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")


qplot(Date, Time2/sph, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Time2/sph, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = iwuTimeWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuTimeLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuTimeLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = iwuTimeBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Waiting to unload time with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")

qplot(Date, Time3/sph, data = rptData, color = Unit) +
  scale_x_date() 
qplot(Date, Time3/sph, data = rptData2, color = Unit) +
  scale_x_date() +
  geom_point(size = 4) +
  guides(colour = guide_legend(override.aes = list(size = 10))) +
  geom_hline(aes(yintercept = sulTimeWorst), color = "red", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulTimeLag  ), color = "yellow", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulTimeLead ), color = "green", size = I(1/2)) + 
  geom_hline(aes(yintercept = sulTimeBest ), color = "blue", size = I(1/2)) +
  labs(title = "Premier 2014 Unloading while stationary time with lines Worst (red), Lagging (yellow), Leading (green), Best (blue)")


