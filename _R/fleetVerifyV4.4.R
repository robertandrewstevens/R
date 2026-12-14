# fleetVerifyV4.4.R
# Robert A. Stevens
# 03/23/15
# Purpose:  Verify Hadoop Fleet Productivity and Financial opportunity report calculations 

# Revisions:
# 1. Port of "fleetVerifyV3.3.R" on PC - changed variable names and data input/output
# 2. Use Separator Engaged to calcuate Seperator Hours, so can check if Separator Hours < 1 for each day
# 3. Fixed error:  'maxPower <- 442 # (kW) - for S690' # not 402 like before (from Excel)

# TO DO:
# 1. Refactor so don't need to cacluate by a fixed number of Units - make it variable
# 2. Test with Querfurt (current version with 2 combines) - make sure values match
# 3. Adapt for Premier Corn (3 combines)

library(RODBC)
library(doBy)

# Constants found in Excel spreadsheet formulas
#maxPower   <- 442    # Max Power (kW) - for S690 (Qft)
#ratedPower <- 405    # Rated Power (kW) - for S690 (Qft)
maxPower   <- 390     # Max Power (kW) - for S680 (Premier)
ratedPower <- 353     # Rated Power (kW) - for S680 (Premier)
potentialPro <- 77.8  # Potential Productivity (tn/hr) - Given?  Where does this come from?
fuelEconOpt  <- 0.91  # Optimal Fuel economy - Given?  Where does this come from?
fieldAvgOpt  <- 3.5   # Optimal field average (l/km) - Given?  Where does this come from?
roadAvgOpt   <- 1.6   # Optimal road average (l/km) - Given?  Where does this come from?
idleOptimal  <- 0.25  # used for Optimal delta Idle (l) - Given?  Where does this come from?
avgLph       <- 48.59 # Avg l/hr, Note: Unit 2 14Nov

# Cost Estimates:
sepDph  <- 500 # Separator Dollars per Hour  ($/hr)
engDph  <- 500 # Engine    Dollars per Hour  ($/hr)
fuelDpl <-   1 # Fuel      Dollars per Liter ($/l)


# Read merged data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# select Premier combines
fileData <- sqlQuery(conn, "SELECT *
                            FROM wds_full_processed_output
                            WHERE serialnumber = '1H0S680SJD0765799' OR
                                  serialnumber = '1H0S680SAD0765810' OR
                                  serialnumber = '1H0S680SKD0765767' OR
                                  serialnumber = '1H0S680SHD0755913'", believeNRows = FALSE)
allData <- fileData
dim(allData)
# Analyze Corn only
fileData <- subset(allData, hmcid == 4) # Corn
dim(fileData)

makeMetrics <- function(rawData) {
  
  # Metrics "given" for PGF13 Unit 1, Unit 2, and Unit 3 (these were calcuated in MATLAB - code somewhere on SVN?)
  Metrics <- data.frame(
    Distance45 = with(rawData, sum(gpssp[ms == 4]/60^2, na.rm = TRUE) + 
                        sum(gpssp[ms == 5]/60^2, na.rm = TRUE)),
    Distance6  = with(rawData, sum(gpssp[ms == 6]/60^2, na.rm = TRUE)),
    Distance7  = with(rawData, sum(gpssp[ms == 7]/60^2, na.rm = TRUE)),
    Distance8  = with(rawData, sum(gpssp[ms == 8]/60^2, na.rm = TRUE)),
    Time1 = with(rawData, sum(ms == 1, na.rm = TRUE)),
    Time2 = with(rawData, sum(ms == 2, na.rm = TRUE)),
    Time3 = with(rawData, sum(ms == 3, na.rm = TRUE)),
    Time4 = with(rawData, sum(ms == 4, na.rm = TRUE)),
    Time5 = with(rawData, sum(ms == 5, na.rm = TRUE)),
    Time6 = with(rawData, sum(ms == 6, na.rm = TRUE)),
    Time7 = with(rawData, sum(ms == 7, na.rm = TRUE)),
    Time8 = with(rawData, sum(ms == 8, na.rm = TRUE)),
    Time0 = with(rawData, sum(ms == 0, na.rm = TRUE)),
    Grain = with(rawData, sum(pro/60^2, na.rm = TRUE)),
    Feed4 = with(rawData, mean(pro[ms == 4], na.rm = TRUE)),
    Feed5 = with(rawData, mean(pro[ms == 5], na.rm = TRUE)),
    FuelGrain = with(rawData, sum(fc/60^2, na.rm = TRUE)/sum(pro/60^2, na.rm = TRUE)),
    Fuel7 = with(rawData, sum(fc[ms == 7]/60^2, na.rm = TRUE)/sum(gpssp[ms == 7]/60^2, na.rm = TRUE)),
    Fuel8 = with(rawData, sum(fc[ms == 8]/60^2, na.rm = TRUE)/sum(gpssp[ms == 8]/60^2, na.rm = TRUE)),
    Fuel12 = with(rawData, sum(fc[ms == 1]/60^2, na.rm = TRUE) + 
                    sum(fc[ms == 2]/60^2, na.rm = TRUE)),
    Power4 = with(rawData, mean(ep[ms == 4], na.rm = TRUE)),
    Power5 = with(rawData, mean(ep[ms == 5], na.rm = TRUE)),
    sepHours = with(rawData, sum(se, na.rm = TRUE)/(60^2))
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
rptData[mapply(is.infinite, rptData)] # check to make sure they are gone

# Calculate required sums and averages

rptidle    <- summaryBy(Time1 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptwaiting <- summaryBy(Time2 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptstation <- summaryBy(Time3 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptTimeSum <- summaryBy(Time  ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptTime1avg <- summaryBy(Time1 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptTime2avg <- summaryBy(Time2 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptTime3avg <- summaryBy(Time3 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptTimeavg  <- summaryBy(Time  ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptTime1avg <- rptTime1avg/(60^2) # convert seconds to hours
rptTime2avg <- rptTime2avg/(60^2) # convert seconds to hours
rptTime3avg <- rptTime3avg/(60^2) # convert seconds to hours
engHpd      <- mean(rptTimeavg/(60^2)) # Average engine hrs/day

rptGrainSum <- summaryBy(Grain ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptFeed5min <- summaryBy(Feed5 ~ Unit, data = rptData[rptData$sepHours >= 1, ], FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptFeed5max <- summaryBy(Feed5 ~ Unit, data = rptData, FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]

rptFuelGrainmin <- summaryBy(FuelGrain ~ Unit, data = rptData, FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptFuelGrainmax <- summaryBy(FuelGrain ~ Unit, data = rptData[rptData$sepHours >= 1, ], FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]
rptFuelGrainavg <- summaryBy(FuelGrain ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]

rptFuel7min <- summaryBy(Fuel7 ~ Unit, data = rptData, FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptFuel7max <- summaryBy(Fuel7 ~ Unit, data = rptData[rptData$sepHours >= 1 & rptData$Distance > 0.04, ], FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]
rptFuel7avg <- summaryBy(Fuel7 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]

rptFuel8min <- summaryBy(Fuel8 ~ Unit, data = rptData, FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptFuel8max <- summaryBy(Fuel8 ~ Unit, data = rptData[rptData$sepHours >= 1 & rptData$Distance > 0.04, ],
                         FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]
rptFuel8avg <- summaryBy(Fuel8 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]

rptFuel12avg <- summaryBy(Fuel12 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptFuel12sum <- summaryBy(Fuel12 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]

rptPower5min    <- summaryBy(Power5 ~ Unit, data = rptData[rptData$sepHours >= 1, ], FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptPower5minPer <- rptPower5min/ratedPower # Max Power efficiency percent
rptPower5max    <- summaryBy(Power5 ~ Unit, data = rptData, FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]
rptPower5maxPer <- rptPower5max/ratedPower # Max Power efficiency percent
rptPower5avg    <- summaryBy(Power5 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPower5avgPer <- rptPower5avg/ratedPower # Average Power efficiency percent

rptPRate5min <- summaryBy(PRate5 ~ Unit, data = rptData, FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
rptPRate5max <- summaryBy(PRate5 ~ Unit, data = rptData[rptData$sepHours >= 1, ],  FUN = function(x) {max(x, na.rm = TRUE)})[ , 2]
rptPRate5avg <- summaryBy(PRate5 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]

rptPTime3avg   <- summaryBy(PTime3 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPTime4avg   <- summaryBy(PTime4 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPTime5avg   <- summaryBy(PTime5 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
rptPTime345avg <- 100*(rptPTime3avg + rptPTime4avg + rptPTime5avg)

rptsumField <- summaryBy(Distance7 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]
rptsumRoad  <- summaryBy(Distance8 ~ Unit, data = rptData, FUN = function(x) {sum(x, na.rm = TRUE)})[ , 2]


# 1. File "Premier_data_summary_2013.xlsx"

# Tab "evaluation w.r.t. best operator"

# Grain Productivity Table - calculated from raw data (CSV files)

gnpTable <- data.frame(
  grain = rptGrainSum,
  time  = rptTimeSum,
  prod  = rptPTime345avg,
  power = rptPower5avg
)

gnpTable$avgTime <- with(gnpTable, (time*prod/100)/3600)
gnpTable$avgProd <- with(gnpTable, grain/avgTime)

#gnpTable$maxPowP <- 100*gnpTable$power/maxPower # % max Power
#gnpTable$optPowM <- 100 - gnpTable$maxPowP # Opportunity (% Power to Max)
#gnpTable$OptPowR <- 100 - 14 - gnpTable$maxPowP # Opportunity (% Power to Rated) - where does 14 come from?
#maxOptPowR <- max(gnpTable$OptPowR)

# 2. File "Performance Financial Opportunity Example.xlsx"

# Tab "Performance Opportunity Space"

# Performance Metric Summary - 2013 Premier Farms

# Faster Grain out of the field

# Grain Productivity (Tn/hr)
gnpWorst <- min(rptFeed5min, na.rm = TRUE)      # 35.50 in table; 26.50 in data
gnpLag   <- min(gnpTable$avgProd, na.rm = TRUE)    # 63.91 (F8)
gnpLead  <- max(gnpTable$avgProd, na.rm = TRUE)    # 68.96 (F7)
gnpBest  <- max(rptFeed5max, na.rm = TRUE)      # 75.80
gnpOpt   <- NA # ((maxOptPowR/100) + 1) * gnpLead  # 77.80 (G22)

# Power efficiency (% Power)
preWorst <- 100*min(rptPower5minPer, na.rm = TRUE) # 79 in table
preLag   <- 100*min(rptPower5avgPer, na.rm = TRUE) # 88 in table
preLead  <- 100*max(rptPower5avgPer, na.rm = TRUE) # 87 in table
preBest  <- 100*max(rptPower5maxPer, na.rm = TRUE) # 90 in table
preOpt   <- 100                                       # always 100%

# Harvest spec. power (Kw/tn/hr)
hspWorst <- max(rptPRate5max, na.rm = TRUE) # 9.30
hspLag   <- max(rptPRate5avg, na.rm = TRUE) # 5.47
hspLead  <- min(rptPRate5avg, na.rm = TRUE) # 4.97
hspBest  <- min(rptPRate5min, na.rm = TRUE) # 4.17
hspOpt   <- NA

# Higher Quality of Job Done

# Harvest fuel efficiency (l/Tn)
hfeWorst <-  max(rptFuelGrainmax, na.rm = TRUE) # 1.77 (J87)
hfeLag   <-  max(rptFuelGrainavg, na.rm = TRUE) # 1.30 (G29, G31)
hfeLead  <-  min(rptFuelGrainavg, na.rm = TRUE) # 1.16 (G30)
hfeBest  <-  min(rptFuelGrainmin, na.rm = TRUE) # 1.00 (J86)
hfeOpt   <-  NA # 0.91 (I29, I30, I31) - given?

# Field Transport Eff (l/km)
fteWorst <- max(rptFuel7max, na.rm = TRUE) # 8.20
fteLag   <- max(rptFuel7avg, na.rm = TRUE) # 5.84
fteLead  <- min(rptFuel7avg, na.rm = TRUE) # 5.23
fteBest  <- min(rptFuel7min, na.rm = TRUE) # 4.17
fteOpt   <- NA # 3.50 (K37, K38, K39) - given?

# Road Transport Eff (l/km)
rteWorst <- max(rptFuel8max, na.rm = TRUE) # 3.78
rteLag   <- max(rptFuel8avg, na.rm = TRUE) # 2.33
rteLead  <- min(rptFuel8avg, na.rm = TRUE) # 1.79
rteBest  <- min(rptFuel8min, na.rm = TRUE) # 1.60
rteOpt   <- NA # rteBest = 1.60 (L37, L38, L39) - Equal to rteBest? No - TBD

# Grain saving ability  
gsaWorst <- NA
gsaLag   <- NA
gsaLead  <- NA
gsaBest  <- NA
gsaOpt   <- NA

# Grain quality level	
gqlWorst <- NA
gqlLag   <- NA
gqlLead  <- NA
gqlBest  <- NA
gqlOpt   <- NA

# Minimize Unproductive fuel

# Idle time (l/day)
idtFuelWorst <- NA
idtFuelLag   <- max(rptFuel12avg, na.rm = TRUE) # 22.0 (C135, C137)
idtFuelLead  <- min(rptFuel12avg, na.rm = TRUE) # 18.0 (C136)
idtFuelBest  <- NA
#idtFuelOpt   <- (idtTimeOpt /idtTimeLag ) * idtFuelLag # calculated below after all other metrics

# Waiting to unload (l/day)
iwuFuelWorst <- NA
#iwuFuelLag   <- (iwuTimeLag /idtTimeLag ) * idtFuelLag  # calculated below after all other metrics
#iwuFuelLead  <- (iwuTimeLead/idtTimeLead) * idtFuelLead # calculated below after all other metrics
iwuFuelBest  <- NA
iwuFuelOpt   <- NA # 0.00

# Unloading while stationary (l/day)
sulFuelWorst <- NA
sulFuelLag   <- NA
sulFuelLead  <- NA
sulFuelBest  <- NA
sulFuelOpt   <- NA # 0.00

# Minimize Unproductive time

# Idle time (hrs)
idtTimeWorst <- NA
idtTimeLag   <- max(rptTime1avg, na.rm = TRUE) # 1.63 (C130, C131)
idtTimeLead  <- min(rptTime1avg, na.rm = TRUE) # 1.50 (C129)
idtTimeBest  <- NA
idtTimeOpt   <- NA # 0.05 * engHpd (I13) - where does 0.05 come from?  5% is the best case?  No - TBD

# Waiting to unload (hrs)
iwuTimeWorst <- NA
iwuTimeLag   <- max(rptTime2avg, na.rm = TRUE) # 0.27 (D129, D131)
iwuTimeLead  <- min(rptTime2avg, na.rm = TRUE) # 0.09 (D130)
iwuTimeBest  <- NA
iwuTimeOpt   <- NA # 0.00

# Unloading while stationary (hrs)
sulTimeWorst <- NA
sulTimeLag   <- max(rptTime3avg, na.rm = TRUE) # 0.27 (E130, E131)
sulTimeLead  <- min(rptTime3avg, na.rm = TRUE) # 0.23 (E129)
sulTimeBest  <- NA
sulTimeOpt   <- NA # 0.00

idtFuelOpt   <- NA # (idtTimeOpt /idtTimeLag ) * idtFuelLag 
iwuFuelLag   <- (iwuTimeLag /idtTimeLag ) * idtFuelLag  
iwuFuelLead  <- (iwuTimeLead/idtTimeLead) * idtFuelLead 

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
  = c(gnpWorst, preWorst, hspWorst, hfeWorst, fteWorst, rteWorst, gsaWorst, gqlWorst, 
      idtFuelWorst, iwuFuelWorst, sulFuelWorst, idtTimeWorst, iwuTimeWorst, sulTimeWorst),
  Lagging.Avg 
  = c(gnpLag  , preLag  , hspLag  , hfeLag  , fteLag  , rteLag  , gsaLag  , gqlLag  , 
      idtFuelLag  , iwuFuelLag  , sulFuelLag  , idtTimeLag  , iwuTimeLag  , sulTimeLag  ),
  Leading.Avg 
  = c(gnpLead , preLead , hspLead , hfeLead , fteLead , rteLead , gsaLead , gqlLead , 
      idtFuelLead , iwuFuelLead , sulFuelLead , idtTimeLead , iwuTimeLead  ,  sulTimeLead),
  Best.Day 
  = c(gnpBest , preBest , hspBest , hfeBest , fteBest , rteBest , gsaBest , gqlBest , 
      idtFuelBest , iwuFuelBest , sulFuelBest , idtTimeBest , iwuTimeBest  ,  sulTimeBest),
  Optimum
  = c(gnpOpt  , preOpt  , hspOpt  , hfeOpt  , fteOpt  , rteOpt  , gsaOpt  , gqlOpt  , 
      idtFuelOpt  , iwuFuelOpt  , sulFuelOpt  , idtTimeOpt  , iwuTimeOpt  , sulTimeOpt   )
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

gpTable$avgTime <- with(gpTable, (time*prod/100)/3600)
gpTable$avgProd <- with(gpTable, grain/avgTime)
gpTable$maxProd <- max(gpTable$avgProd)
gpTable$gnpSave <- with(gpTable, ifelse(avgProd == maxProd, NA, avgTime - grain/maxProd))
gpTable$maxPowP <- 100*gpTable$power/maxPower # % max Power
gpTable$optPowM <- 100 - gpTable$maxPowP # Opportunity (% Power to Max)
gpTable$OptPowR <- 100 - 14 - gpTable$maxPowP # Opportunity (% Power to Rated) - where does 14 come from?
gpTable$minOptR <- min(gpTable$OptPowR)
gpTable$potProd <- with(gpTable, ifelse(OptPowR == minOptR, avgProd, ((OptPowR - minOptR)/100 + 1)*avgProd))
gpTable$pruSave <- with(gpTable, avgTime - grain/potProd)
gpTable$dProd   <- with(gpTable, avgTime - grain/potentialPro) # delta Tn/hr (%)
gpTable$minFuel <- min(gpTable$fuel) # min Season Average Fuel economy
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

itTable$minWait <- min(itTable$waiting)
itTable$dWait <- with(itTable, ifelse(waiting == minWait, NA, (waiting - minWait)/3600))
itTable$minStat <- min(itTable$station)
itTable$dStat <- with(itTable, ifelse(station == minStat, NA, (station - minStat)/3600))
itTable$dWaitOpt <- itTable$waiting/3600
itTable$dStatOpt <- itTable$station/3600

iwuTimeLml <- sum(itTable$dWait, na.rm = TRUE) # (D16)  Idle wating to UL , Time Opportunity, match Leading (C53)
sulTimeLml <- sum(itTable$dStat, na.rm = TRUE) # (F16)  Stationary UL     , Time Opportunity, match Leading (C54)

# Time Opportunity Optimal

# All match optimal (Time Savings) Table

gnpTimeOpt <- sum(gpTable$dProd, na.rm = TRUE)    # (H24)  Grain productivity, Time Opportunity, Optimal (D51)
pruTimeOpt <- 0.0                                 # (   )  Power utilization , Time Opportunity, Optimal (D52) - why 0?
iwuTimeOpt <- sum(itTable$dWaitOpt, na.rm = TRUE) # (G16)  Idle wating to UL , Time Opportunity, Optimal (D53)
sulTimeOpt <- sum(itTable$dStatOpt, na.rm = TRUE) # (H16)  Stationary UL     , Time Opportunity, Optimal (D54)

# Fuel Opportunity match Leading

# Liters/Tn Grain Table

hfeFuelLml <- sum(gpTable$fuelPot, na.rm = TRUE) # (H32)  Harvest fuel efficiency, Fuel Opportunity, match Leading (C59)

# Field Transport Efficiency Table - calculated from raw data (CSV files)

transTable <- data.frame(
  fieldAvg = rptFuel7avg,
  roadAvg  = rptFuel8avg,
  sumField = rptsumField,
  sumRoad  = rptsumRoad
)

transTable$minField <- min(transTable$fieldAvg)
transTable$dField   <- with(transTable, ifelse(fieldAvg == minField, NA, fieldAvg - minField)) # delta(best) field
transTable$fieldSav <- with(transTable, dField * sumField) # savings potential field (l)
transTable$fieldOpt <- with(transTable, sumField*(fieldAvg - fieldAvgOpt)) # Optimal savings potential field (l)

transTable$minRoad <- min(transTable$roadAvg)
transTable$dRoad   <- with(transTable, ifelse(roadAvg == minRoad, NA, roadAvg - minRoad)) # delta(best) road
transTable$roadSav <- with(transTable, dRoad * sumRoad) # savings potential road (l)
transTable$roadOpt <- with(transTable, sumRoad*(roadAvg - roadAvgOpt)) # Optimal savings potential road (l)

# Fuel during idle Table + Idle waiting to UL Table + Stationary UL Table - calculated from raw data (CSV files)

fdiTable <- data.frame(
  fuel = rptFuel12sum,
  idle = rptidle,
  iwul = rptwaiting,
  stat = rptstation
)

fdiTable$minFuel    <- min(fdiTable$fuel)
fdiTable$dIdle      <- with(fdiTable, ifelse(fuel == minFuel, NA, fuel - minFuel)) # Lag = Lead, delta Idle (l)
fdiTable$dIdleOpt   <- idleOptimal * fdiTable$minFuel  # Optimal, delta Idle (l)
fdiTable$iwulOpt    <- with(fdiTable, fuel*iwul/idle) # Idle wating to UL Optimal (l)
fdiTable$miniwulOpt <- min(fdiTable$iwulOpt)
fdiTable$iwulLL     <- with(fdiTable, ifelse(iwulOpt == miniwulOpt, NA, iwulOpt - miniwulOpt)) # Lag = Lead, delta Idle (l)
fdiTable$sulFuel    <- fdiTable$stat * avgLph / 3600 # Stationary UL fuel (l)
fdiTable$minsulFuel <- min(fdiTable$sulFuel)
fdiTable$sulLL      <- with(fdiTable, ifelse(sulFuel == minsulFuel, NA, sulFuel - minsulFuel)) # Stationary UL Lag = Lead (l)

fteFuelLml <- sum(transTable$fieldSav, na.rm = TRUE) # (I40)  Field Transport Eff    , Fuel Opportunity, match Leading (C60)
rteFuelLml <- sum(transTable$roadSav, na.rm = TRUE)  # (J40)  Road Transport Eff     , Fuel Opportunity, match Leading (C61)
idtFuelLml <- sum(fdiTable$dIdle, na.rm = TRUE)      # (E46)  Idle time              , Fuel Opportunity, match Leading (C62)
iwuFuelLml <- sum(fdiTable$iwulLL, na.rm = TRUE)     # (F53)  Idle waiting to unload , Fuel Opportunity, match Leading (C63)
sulFuelLml <- sum(fdiTable$sulLL, na.rm = TRUE)      # (E59)  Stationary UL          , Fuel Opportunity, match Leading (C64)

# Fuel Opportunity Optimal
hfeFuelOpt <- sum(gpTable$fuelOpt, na.rm = TRUE)     # (J32)  Harvest fuel efficiency, Fuel Opportunity, Optimal (D59)
fteFuelOpt <- sum(transTable$fieldOpt, na.rm = TRUE) # (M40)  Field Transport Eff    , Fuel Opportunity, Optimal (D60)
rteFuelOpt <- sum(transTable$roadOpt, na.rm = TRUE)  # (N40)  Road Transport Eff     , Fuel Opportunity, Optimal (D61)
idtFuelOpt <- sum(fdiTable$dIdleOpt, na.rm = TRUE)   # (F46)  Idle time              , Fuel Opportunity, Optimal (D62)
iwuFuelOpt <- sum(fdiTable$iwulOpt, na.rm = TRUE)    # (G53)  Idle waiting to unload , Fuel Opportunity, Optimal (D63)
sulFuelOpt <- sum(fdiTable$sulFuel, na.rm = TRUE)    # (F59)  Stationary UL          , Fuel Opportunity, Optimal (D64)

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

totCostLml <- totTimeCostLml + totFuelCostLml # Cost Opportunity, Lag match Leading, Totals (E67)

# Column F

# Time Cost Opportunity

gnpTimeCostOpt <- sepDph * gnpTimeOpt # Grain productivity, Time Cost Opportunity, Optimal (F51)
pruTimeCostOpt <- sepDph * pruTimeOpt # Power utilization , Time Cost Opportunity, Optimal (F52)
iwuTimeCostOpt <- engDph * iwuTimeOpt # Idle wating to UL , Time Cost Opportunity, Optimal (F53)
sulTimeCostOpt <- engDph * sulTimeOpt # Stationary UL     , Time Cost Opportunity, Optimal (F54)

# Total Time Cost Opportunity, Optimal (F55)
totTimeCostOpt <- gnpTimeCostOpt + pruTimeCostOpt + iwuTimeCostOpt + sulTimeCostOpt

# Fuel Cost Opportunity

hfeFuelCostOpt <- fuelDpl * hfeFuelOpt # Harvest fuel efficiency, Fuel Cost Opportunity, Optimal (F59)
fteFuelCostOpt <- fuelDpl * fteFuelOpt # Field Transport Eff    , Fuel Cost Opportunity, Optimal (F60)
rteFuelCostOpt <- fuelDpl * rteFuelOpt # Road Transport Eff     , Fuel Cost Opportunity, Optimal (F61)
idtFuelCostOpt <- fuelDpl * idtFuelOpt # Idle time              , Fuel Cost Opportunity, Optimal (F62)
iwuFuelCostOpt <- fuelDpl * iwuFuelOpt # Idle waiting to unload , Fuel Cost Opportunity, Optimal (F63)
sulFuelCostOpt <- fuelDpl * sulFuelOpt # Stationary UL          , Fuel Cost Opportunity, Optimal (F64)

# Total Fuel Cost Opportunity, Optimal (F65)
totFuelCostOpt <- hfeFuelCostOpt + fteFuelCostOpt + rteFuelCostOpt + idtFuelCostOpt + iwuFuelCostOpt + sulFuelCostOpt

totCostOpt <- totTimeCostOpt + totFuelCostOpt # Cost Opportunity, Optimal, Totals (F67)

# Make tables to display results:  Table 1, Table 2, summary

# Time Opportunity (hr), Cost Opportunity ($)

data.frame(
  Category 
  = c("Grain productivity", "Power utilization ", "Idle wating to UL ", "Stationary UL     ", "Totals"),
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

data.frame(
  Category 
  = c("Harvest fuel efficiency", "Field Transport Eff    ", "Road Transport Eff     ", "Idle time              ", 
      "Idle waiting to unload ", "Stationary UL          ", "Totals"),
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


# investigations on discrepancies or odd values

fteFuelOpt
transTable$fieldOpt
sum(transTable$fieldOpt)

#transTable <- data.frame(
#  fieldAvg = rptFuel7avg,
#  roadAvg  = rptFuel8avg,
#  sumField = rptsumField,
#  sumRoad  = rptsumRoad
#)

#transTable$minField <- min(transTable$fieldAvg)
#transTable$dField   <- with(transTable, ifelse(fieldAvg == minField, NA, fieldAvg - minField)) # delta(best) field
#transTable$fieldSav <- with(transTable, dField * sumField) # savings potential field (l)
#transTable$fieldOpt <- with(transTable, sumField*(fieldAvg - fieldAvgOpt)) # Optimal savings potential field (l)

min(transTable$fieldAvg) # need to add 'na.rm = TRUE'?

transTable
rptFuel7avg
rptsumField

# root-cause: Premier 2013 Opt = 3.5 l/km, but combines 2 & 3 were better than that!

rptFuel8avg
max(rptFuel8avg, na.rm = TRUE)
min(rptFuel8avg, na.rm = TRUE)

summaryBy(Fuel8 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})[ , 2]
summaryBy(Fuel8 ~ Unit, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})
summaryBy(Fuel8 ~ Unit + Date, data = rptData, FUN = function(x) {mean(x, na.rm = TRUE)})

with(rptData, table(Date))
with(fileData, table(ms)) # only 20 records in MS = 8!
with(fileData, table(serialnumber, ms))

# root-cause:  only 1 of 4 combines had MS = 8 epochs, so Lag = Lead = Best - filter applied to ISE?

gnpLag
gnpWorst

#gnpWorst <- min(rptFeed5min, na.rm = TRUE)      # 35.50 in table; 26.50 in data
#gnpLag   <- min(gnpTable$avgProd, na.rm = TRUE)    # 63.91 (F8)

min(rptFeed5min, na.rm = TRUE)
rptFeed5min

min(gnpTable$avgProd, na.rm = TRUE)
gnpTable$avgProd
gnpTable
with(gnpTable, grain/avgTime)

#rptFeed5min <- summaryBy(Feed5 ~ Unit, data = rptData[rptData$sepHours >= 1, ], FUN = function(x) {min(x, na.rm = TRUE)})[ , 2]
summaryBy(Feed5 ~ Unit, data = rptData[rptData$sepHours >= 1, ], FUN = function(x) {min(x, na.rm = TRUE)})
summaryBy(Feed5 ~ Unit, data = rptData, FUN = function(x) {min(x, na.rm = TRUE)})

summaryBy(sepHours ~ Date, data = rptData[rptData$Unit == 4, ], FUN = function(x) {sum(x, na.rm = TRUE)})

with(fileData[fileData$serialnumber == '1H0S680SHD0755913', ], table(Date))/(60^2)
with(fileData[fileData$serialnumber == '1H0S680SHD0755913', ], table(Date, se))/(60^2)
