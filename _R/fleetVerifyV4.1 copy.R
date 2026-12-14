# fleetVerifyV4.0.R
# Robert A. Stevens
# 03/06/15
# Purpose:  Verify Hadoop Fleet Productivity and Financial opportunity report calculations 
#           using Querfurt 2014 data.         

# Revisions:
# 1. Port of "fleetVerifyV3.3.R" on PC - changed variable names and data input/output
# 2. Use Separator Engaged to calcuate Seperator Hours, so can check if Separator Hours < 1 for each day
# 3. fixed error:  'maxPower <- 442 # (kW) - for S690' # not 402 like before (from Excel)

# TO DO:


library("RODBC")

# Read merged data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# select Querfurt combines
# 1 = 1Z0S690TEEM093845
# 2 = 1Z0S690TCEM093832
allData <- sqlQuery(conn, "SELECT *
                           FROM wds_full_processed_output
                           WHERE serialnumber = '1Z0S690TEEM093845' OR
                                 serialnumber = '1Z0S690TCEM093832'", believeNRows = FALSE)
dim(allData)
# Analyze Wheat only
wheat <- c(26, 27, 28, 29, 30, 31, 32)
fileData <- subset(allData, hmcid %in% wheat)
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
    PTime3	 <- Time3/Time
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

makeReport <- function(rawData) {
  fileDates <- sort(unique(rawData$Date))
  for (i in 1:length(fileDates)) {
    Metrics <- makeMetrics(rawData[rawData$Date == fileDates[i], ])
    Metrics$Date <- fileDates[i]
    if (i == 1) report <- Metrics
    else report<- rbind(report, Metrics)
  }
  report
}

combineMetrics1 <- makeReport(fileData[fileData$serialnumber == '1Z0S690TEEM093845', ])
combineMetrics2 <- makeReport(fileData[fileData$serialnumber == '1Z0S690TCEM093832', ])

# PerformanceMetricSummaryV2.1.R
# Robert A. Stevens, 03/06/15
# Verify Querfurt Fleet Productivity Report - 1st 1 day then all days

# Constants found in Excel spreadsheet formulas
#maxPower   <- 442   # Max Power (kW) - for S690
ratedPower <- 405   # Rated Power (kW) - for S690

combineMetrics1$Unit <- 1
combineMetrics2$Unit <- 2

reportData <- rbind(combineMetrics1, combineMetrics2)

reportData[mapply(is.infinite, reportData)]
reportData[mapply(is.infinite, reportData)] <- NA
reportData[mapply(is.infinite, reportData)]

# Calculate required sums and averages

reportTime1avg <- c(mean(reportData$Time1[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Time1[reportData$Unit == 2], na.rm = TRUE))
reportTime1avg <- reportTime1avg/(60^2) # convert seconds to hours

reportTime2avg <- c(mean(reportData$Time2[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Time2[reportData$Unit == 2], na.rm = TRUE))
reportTime2avg <- reportTime2avg/(60^2) # convert seconds to hours

reportTime3avg <- c(mean(reportData$Time3[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Time3[reportData$Unit == 2], na.rm = TRUE))
reportTime3avg <- reportTime3avg/(60^2) # convert seconds to hours

reportTimeSum <- c(sum(reportData$Time[reportData$Unit == 1], na.rm = TRUE), 
                   sum(reportData$Time[reportData$Unit == 2], na.rm = TRUE))

reportTimeavg <- c(mean(reportData$Time[reportData$Unit == 1], na.rm = TRUE), 
                   mean(reportData$Time[reportData$Unit == 2], na.rm = TRUE)) 
engHpd <- mean(reportTimeavg/(60^2)) # Average engine hrs/day (for 3 report combines) = 11.1 in Excel

reportGrainSum <- c(sum(reportData$Grain[reportData$Unit == 1], na.rm = TRUE), 
                    sum(reportData$Grain[reportData$Unit == 2], na.rm = TRUE))

reportFeed5min <- c(min(reportData$Feed5[reportData$Unit == 1 & reportData$sepHours >= 1], na.rm = TRUE), 
                    min(reportData$Feed5[reportData$Unit == 2 & reportData$sepHours >= 1], na.rm = TRUE))

reportFeed5max <- c(max(reportData$Feed5[reportData$Unit == 1], na.rm = TRUE), 
                    max(reportData$Feed5[reportData$Unit == 2], na.rm = TRUE))

reportFuelGrainmin <- c(min(reportData$FuelGrain[reportData$Unit == 1], na.rm = TRUE), 
                        min(reportData$FuelGrain[reportData$Unit == 2], na.rm = TRUE))

reportFuelGrainmax <- c(max(reportData$FuelGrain[reportData$Unit == 1 & reportData$sepHours >= 1], na.rm = TRUE), 
                        max(reportData$FuelGrain[reportData$Unit == 2 & reportData$sepHours >= 1], na.rm = TRUE))

reportFuelGrainavg <- c(mean(reportData$FuelGrain[reportData$Unit == 1], na.rm = TRUE), 
                        mean(reportData$FuelGrain[reportData$Unit == 2], na.rm = TRUE))

reportFuel7min <- c(min(reportData$Fuel7[reportData$Unit == 1], na.rm = TRUE), 
                    min(reportData$Fuel7[reportData$Unit == 2], na.rm = TRUE))

reportFuel7max <- c(max(reportData$Fuel7[reportData$Unit == 1 & 
                                         reportData$sepHours >= 1 & 
                                         reportData$Distance > 0.04], na.rm = TRUE), 
                    max(reportData$Fuel7[reportData$Unit == 2 & 
                                         reportData$sepHours >= 1 & 
                                         reportData$Distance > 0.04], na.rm = TRUE))

reportFuel7avg <- c(mean(reportData$Fuel7[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Fuel7[reportData$Unit == 2], na.rm = TRUE))

reportFuel8min <- c(min(reportData$Fuel8[reportData$Unit == 1], na.rm = TRUE), 
                    min(reportData$Fuel8[reportData$Unit == 2], na.rm = TRUE))

reportFuel8max <- c(max(reportData$Fuel8[reportData$Unit == 1 & 
                                         reportData$sepHours >= 1 &
                                         reportData$Distance > 0.04], na.rm = TRUE), 
                    max(reportData$Fuel8[reportData$Unit == 2 &
                                         reportData$sepHours >= 1 &
                                         reportData$Distance > 0.04], na.rm = TRUE))

reportFuel8avg <- c(mean(reportData$Fuel8[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Fuel8[reportData$Unit == 2], na.rm = TRUE))

reportFuel12avg <- c(mean(reportData$Fuel12[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$Fuel12[reportData$Unit == 2], na.rm = TRUE))

reportPower5min <- c(min(reportData$Power5[reportData$Unit == 1 & reportData$sepHours >= 1], na.rm = TRUE), 
                     min(reportData$Power5[reportData$Unit == 2 & reportData$sepHours >= 1], na.rm = TRUE))

reportPower5minPer <- reportPower5min/ratedPower # Max Power efficiency percent

reportPower5max <- c(max(reportData$Power5[reportData$Unit == 1], na.rm = TRUE), 
                     max(reportData$Power5[reportData$Unit == 2], na.rm = TRUE))

reportPower5maxPer <- reportPower5max/ratedPower # Max Power efficiency percent

reportPower5avg <- c(mean(reportData$Power5[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$Power5[reportData$Unit == 2], na.rm = TRUE))

reportPower5avgPer <- reportPower5avg/ratedPower # Average Power efficiency percent

reportPRate5min <- c(min(reportData$PRate5[reportData$Unit == 1], na.rm = TRUE), 
                     min(reportData$PRate5[reportData$Unit == 2], na.rm = TRUE))

reportPRate5max <- c(max(reportData$PRate5[reportData$Unit == 1 & reportData$sepHours >= 1], na.rm = TRUE), 
                     max(reportData$PRate5[reportData$Unit == 2 & reportData$sepHours >= 1], na.rm = TRUE))

reportPRate5avg <- c(mean(reportData$PRate5[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$PRate5[reportData$Unit == 2], na.rm = TRUE))

reportPTime3avg <- c(mean(reportData$PTime3[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$PTime3[reportData$Unit == 2], na.rm = TRUE))

reportPTime4avg <- c(mean(reportData$PTime4[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$PTime4[reportData$Unit == 2], na.rm = TRUE))

reportPTime5avg <- c(mean(reportData$PTime5[reportData$Unit == 1], na.rm = TRUE), 
                     mean(reportData$PTime5[reportData$Unit == 2], na.rm = TRUE))

reportPTime345avg <- 100*(reportPTime3avg + reportPTime4avg + reportPTime5avg)

# 1. File "Premier_data_summary_2013.xlsx"

# Tab "evaluation w.r.t. best operator"

# Grain Productivity Table - calculated from raw data (CSV files)

gnpTable <- data.frame(
  grain = reportGrainSum,
  time  = reportTimeSum,
  prod  = reportPTime345avg,
  power = reportPower5avg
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
gnpWorst <- min(reportFeed5min, na.rm = TRUE)      # 35.50 in table; 26.50 in data
gnpLag   <- min(gnpTable$avgProd, na.rm = TRUE)    # 63.91 (F8)
gnpLead  <- max(gnpTable$avgProd, na.rm = TRUE)    # 68.96 (F7)
gnpBest  <- max(reportFeed5max, na.rm = TRUE)      # 75.80
gnpOpt   <- NA # ((maxOptPowR/100) + 1) * gnpLead  # 77.80 (G22)

# Power efficiency (% Power)
preWorst <- 100*min(reportPower5minPer, na.rm = TRUE) # 79 in table
preLag   <- 100*min(reportPower5avgPer, na.rm = TRUE) # 88 in table
preLead  <- 100*max(reportPower5avgPer, na.rm = TRUE) # 87 in table
preBest  <- 100*max(reportPower5maxPer, na.rm = TRUE) # 90 in table
preOpt   <- 100                                       # always 100%

# Harvest spec. power (Kw/tn/hr)
hspWorst <- max(reportPRate5max, na.rm = TRUE) # 9.30
hspLag   <- max(reportPRate5avg, na.rm = TRUE) # 5.47
hspLead  <- min(reportPRate5avg, na.rm = TRUE) # 4.97
hspBest  <- min(reportPRate5min, na.rm = TRUE) # 4.17
hspOpt   <- NA

# Higher Quality of Job Done

# Harvest fuel efficiency (l/Tn)
hfeWorst <-  max(reportFuelGrainmax, na.rm = TRUE) # 1.77 (J87)
hfeLag   <-  max(reportFuelGrainavg, na.rm = TRUE) # 1.30 (G29, G31)
hfeLead  <-  min(reportFuelGrainavg, na.rm = TRUE) # 1.16 (G30)
hfeBest  <-  min(reportFuelGrainmin, na.rm = TRUE) # 1.00 (J86)
hfeOpt   <-  NA # 0.91 (I29, I30, I31) - given?

# Field Transport Eff (l/km)
fteWorst <- max(reportFuel7max, na.rm = TRUE) # 8.20
fteLag   <- max(reportFuel7avg, na.rm = TRUE) # 5.84
fteLead  <- min(reportFuel7avg, na.rm = TRUE) # 5.23
fteBest  <- min(reportFuel7min, na.rm = TRUE) # 4.17
fteOpt   <- NA # 3.50 (K37, K38, K39) - given?

# Road Transport Eff (l/km)
rteWorst <- max(reportFuel8max, na.rm = TRUE) # 3.78
rteLag   <- max(reportFuel8avg, na.rm = TRUE) # 2.33
rteLead  <- min(reportFuel8avg, na.rm = TRUE) # 1.79
rteBest  <- min(reportFuel8min, na.rm = TRUE) # 1.60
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
idtFuelLag   <- max(reportFuel12avg, na.rm = TRUE) # 22.0 (C135, C137)
idtFuelLead  <- min(reportFuel12avg, na.rm = TRUE) # 18.0 (C136)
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
idtTimeLag   <- max(reportTime1avg, na.rm = TRUE) # 1.63 (C130, C131)
idtTimeLead  <- min(reportTime1avg, na.rm = TRUE) # 1.50 (C129)
idtTimeBest  <- NA
idtTimeOpt   <- NA # 0.05 * engHpd (I13) - where does 0.05 come from?  5% is the best case?  No - TBD

# Waiting to unload (hrs)
iwuTimeWorst <- NA
iwuTimeLag   <- max(reportTime2avg, na.rm = TRUE) # 0.27 (D129, D131)
iwuTimeLead  <- min(reportTime2avg, na.rm = TRUE) # 0.09 (D130)
iwuTimeBest  <- NA
iwuTimeOpt   <- NA # 0.00

# Unloading while stationary (hrs)
sulTimeWorst <- NA
sulTimeLag   <- max(reportTime3avg, na.rm = TRUE) # 0.27 (E130, E131)
sulTimeLead  <- min(reportTime3avg, na.rm = TRUE) # 0.23 (E129)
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

# FinancialOpportunitySpaceV2.1.R
# Robert A. Stevens, 03/06/15

# Verify Querfurt Fleet Cost Report - 1st 1 day then all days

# Read and process data that was used for the calculations (Premier 2013 - 3 combines)

# 1. File "Premier_data_summary_2013.xlsx"

# Tab "evaluation w.r.t. best operator"

# Constants found in Excel spreadsheet formulas
maxPower     <- 442   # (kW) - for S690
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

# Time Opportunity match Leading

# Grain Productivity Table - calculated from raw data (CSV files)

reportgrain <- c(sum(reportData$Grain[reportData$Unit == 1], na.rm = TRUE), 
                 sum(reportData$Grain[reportData$Unit == 2], na.rm = TRUE))

reporttime <- c(sum(reportData$Time[reportData$Unit == 1], na.rm = TRUE), 
                sum(reportData$Time[reportData$Unit == 2], na.rm = TRUE))

reportprod3 <- c(mean(reportData$PTime3[reportData$Unit == 1], na.rm = TRUE), 
                 mean(reportData$PTime3[reportData$Unit == 2], na.rm = TRUE))
reportprod4 <- c(mean(reportData$PTime4[reportData$Unit == 1], na.rm = TRUE), 
                 mean(reportData$PTime4[reportData$Unit == 2], na.rm = TRUE))
reportprod5 <- c(mean(reportData$PTime5[reportData$Unit == 1], na.rm = TRUE), 
                 mean(reportData$PTime5[reportData$Unit == 2], na.rm = TRUE))
reportprod <- 100*(reportprod3 + reportprod4 + reportprod5)

reportpower <- c(mean(reportData$Power5[reportData$Unit == 1], na.rm = TRUE), 
                 mean(reportData$Power5[reportData$Unit == 2], na.rm = TRUE))

reportfuel <- c(mean(reportData$FuelGrain[reportData$Unit == 1], na.rm = TRUE), 
                mean(reportData$FuelGrain[reportData$Unit == 2], na.rm = TRUE))

gpTable <- data.frame(
  grain = reportgrain,
  time  = reporttime,
  prod  = reportprod,
  power = reportpower,
  fuel  = reportfuel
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

reportwaiting <- c(sum(reportData$Time2[reportData$Unit == 1], na.rm = TRUE), 
                   sum(reportData$Time2[reportData$Unit == 2], na.rm = TRUE))

reportstation <- c(sum(reportData$Time3[reportData$Unit == 1], na.rm = TRUE), 
                   sum(reportData$Time3[reportData$Unit == 2], na.rm = TRUE))

itTable <- data.frame(
  waiting = reportwaiting,
  station = reportstation
)

itTable$minWait <- min(itTable$waiting)
itTable$dWait <- with(itTable, ifelse(waiting == minWait, NA, (waiting - minWait)/3600))
itTable$minStat <- min(itTable$station)
itTable$dStat <- with(itTable, ifelse(station == minStat, NA, (station - minStat)/3600))
itTable$dWaitOpt <- itTable$waiting/3600
itTable$dStatOpt <- itTable$station/3600
itTable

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

reportfieldAvg <- c(mean(reportData$Fuel7[reportData$Unit == 1], na.rm = TRUE), 
                    mean(reportData$Fuel7[reportData$Unit == 2], na.rm = TRUE))

reportroadAvg <- c(mean(reportData$Fuel8[reportData$Unit == 1], na.rm = TRUE), 
                   mean(reportData$Fuel8[reportData$Unit == 2], na.rm = TRUE))

reportsumField <- c(sum(reportData$Distance7[reportData$Unit == 1], na.rm = TRUE), 
                    sum(reportData$Distance7[reportData$Unit == 2], na.rm = TRUE))

reportsumRoad <- c(sum(reportData$Distance8[reportData$Unit == 1], na.rm = TRUE), 
                   sum(reportData$Distance8[reportData$Unit == 2], na.rm = TRUE))

transTable <- data.frame(
  fieldAvg = reportfieldAvg,
  roadAvg = reportroadAvg,
  sumField = reportsumField,
  sumRoad = reportsumRoad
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

reportfuel <- c(sum(reportData$Fuel12[reportData$Unit == 1], na.rm = TRUE), 
                sum(reportData$Fuel12[reportData$Unit == 2], na.rm = TRUE))

reportidle <- c(sum(reportData$Time1[reportData$Unit == 1], na.rm = TRUE), 
                sum(reportData$Time1[reportData$Unit == 2], na.rm = TRUE))

# dicovered already used in itTable, so redundant - fix? (could just make one input summary statistics table)
reportiwul <- c(sum(reportData$Time2[reportData$Unit == 1], na.rm = TRUE), 
                sum(reportData$Time2[reportData$Unit == 2], na.rm = TRUE))

# dicovered already used in itTable, so redundant - fix? (could just make one input summary statistics table)
reportstat <- c(sum(reportData$Time3[reportData$Unit == 1], na.rm = TRUE), 
                sum(reportData$Time3[reportData$Unit == 2], na.rm = TRUE))

fdiTable <- data.frame(
  fuel = reportfuel,
  idle = reportidle,
  iwul = reportiwul,
  stat = reportstat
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
