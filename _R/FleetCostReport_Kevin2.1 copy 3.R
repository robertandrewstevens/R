# FinancialOpportunitySpaceV1.0.R
# Robert A. Stevens, 1/29/15

# From: Pfeiffer Dohn W
# Sent: Wednesday, February 26, 2014 2:16 PM
# To: Stevens Robert A
# Cc: Seusy Michael C; Blank Dr. Sebastian
# Subject: Performance & Financial Opportunity Space Analysis
#
# I have completed the remaining calculations in Excel to summarize the year end Performance and Opportunity Space
# using the Premier Data.  This is our target for what needs to be put into a script on the backend to enable the
# customer data to be analyzed that will be coming in through the CE program and I have asked Andy to lead this effort
# to turn this into a backend script.
#
# Michael, Andy will reach out to you for the backend system help that will be needed.
#
# There are two files that summarize the analysis technique:
#
# Premier_data_summary_2013.xlsx
#   shows the daily and year end summary by unit plus aggregated performance calculations
#
# Performance Financial Opportunity Example.xlsx
#   take the results from the above document and creates a performance and a financial continuum as illustrated on
#   financial tab
#
# Using this technique, we will see precisely what the continuum of financial and performance opportunity space is for
# existing customers and how both decision support and automation can be used to realize this and also shape into
# something we offer in a Web UI within the toolset.
#
# We will touch on this briefly in our next project discussion on Friday.

# Read and process data that was used for the calculations (Premier 2013 - 3 combines)

library(doBy)

#setwd("C://Development//Repositories//COPBR//trunk//fleet-cost-report")
setwd("~/")

filename <- "AllFleetData.csv"

# read each file, create Unit number variable, and then merge (with rbind)

AllData <- read.csv(filename, header = TRUE, as.is = TRUE)
str(AllData) # lots of numeric variables are "chr", not "num" - coerced later?

AllData <- within(AllData, {
  totalsephours <- as.numeric(totalsephours)
  distance45    <- as.numeric(distance45)
  distance6     <- as.numeric(distance6)
  distance7     <- as.numeric(distance7)
  distance8     <- as.numeric(distance8)
  speed45       <- as.numeric(speed45)
  area          <- as.numeric(area)
  grain         <- as.numeric(grain)
  moisture      <- as.numeric(moisture)
  feed4         <- as.numeric(feed4)
  feed5         <- as.numeric(feed5)
  fuelgrain     <- as.numeric(fuelgrain)
  fuel7         <- as.numeric(fuel7)
  fuel8         <- as.numeric(fuel8)
  fuel12        <- as.numeric(fuel12)
  power4        <- as.numeric(power4)
  power5        <- as.numeric(power5)
})

str(AllData)

AllData[mapply(is.infinite, AllData)] # just checking for "Inf" values

customers <- unique(AllData$metrics.customer)
customers

N <- 1e4

# should be able to avoid this or at least define a data.frame with NULL values then add to it
sumTable <- data.frame(crop           = rep(NA, N),
                       customer       = rep(NA, N),
                       gnpTimeLml     = rep(NA, N), 
                       pruTimeLml     = rep(NA, N), 
                       iwuTimeLml     = rep(NA, N), 
                       sulTimeLml     = rep(NA, N), 
                       totTimeLml     = rep(NA, N),
                       gnpTimeOpt     = rep(NA, N), 
                       pruTimeOpt     = rep(NA, N), 
                       iwuTimeOpt     = rep(NA, N), 
                       sulTimeOpt     = rep(NA, N), 
                       totTimeOpt     = rep(NA, N),
                       gnpTimeCostLml = rep(NA, N), 
                       pruTimeCostLml = rep(NA, N), 
                       iwuTimeCostLml = rep(NA, N), 
                       sulTimeCostLml = rep(NA, N), 
                       totTimeCostLml = rep(NA, N),
                       gnpTimeCostOpt = rep(NA, N), 
                       pruTimeCostOpt = rep(NA, N), 
                       iwuTimeCostOpt = rep(NA, N), 
                       sulTimeCostOpt = rep(NA, N), 
                       totTimeCostOpt = rep(NA, N),
                       hfeFuelLml     = rep(NA, N), 
                       fteFuelLml     = rep(NA, N), 
                       rteFuelLml     = rep(NA, N), 
                       idtFuelLml     = rep(NA, N), 
                       iwuFuelLml     = rep(NA, N), 
                       sulFuelLml     = rep(NA, N), 
                       totFuelLml     = rep(NA, N),
                       hfeFuelOpt     = rep(NA, N), 
                       fteFuelOpt     = rep(NA, N), 
                       rteFuelOpt     = rep(NA, N), 
                       idtFuelOpt     = rep(NA, N), 
                       iwuFuelOpt     = rep(NA, N), 
                       sulFuelOpt     = rep(NA, N), 
                       totFuelOpt     = rep(NA, N),
                       hfeFuelCostLml = rep(NA, N), 
                       fteFuelCostLml = rep(NA, N), 
                       rteFuelCostLml = rep(NA, N), 
                       idtFuelCostLml = rep(NA, N), 
                       iwuFuelCostLml = rep(NA, N), 
                       sulFuelCostLml = rep(NA, N), 
                       totFuelCostLml = rep(NA, N),
                       hfeFuelCostOpt = rep(NA, N), 
                       fteFuelCostOpt = rep(NA, N), 
                       rteFuelCostOpt = rep(NA, N), 
                       idtFuelCostOpt = rep(NA, N), 
                       iwuFuelCostOpt = rep(NA, N), 
                       sulFuelCostOpt = rep(NA, N), 
                       totFuelCostOpt = rep(NA, N),
                       totCostLml     = rep(NA, N),
                       totCostOpt     = rep(NA, N), 
                       stringsAsFactors = TRUE)   

rowNumber <- 1

for(i in 1:length(customers)) {
  
  CustomerData <- subset(AllData, metrics.customer == customers[i])
  
  crops <- unique(CustomerData$cropfamily)
  
  for(j in 1:length(crops)) {
    tryCatch({reportData <- subset(CustomerData, cropfamily == crops[j])
              
    # these 'with' statements should be done once outside of the 'for' loop
    reportData$Time     <- with(reportData, time1 + time2 + time3 + time4 + time5 + time6 + time7 + time8 + time0)
    reportData$Distance <- with(reportData, distance45 + distance6 + distance7 + distance8)
    reportData$PRate4   <- with(reportData, power4/feed4)
    reportData$PRate5   <- with(reportData, power5/feed5 )
    reportData$PDist45  <- with(reportData, distance45/Distance)
    reportData$PDist6   <- with(reportData, distance6/Distance)
    reportData$PDist7   <- with(reportData, distance7/Distance)
    reportData$PDist8	  <- with(reportData, distance8/Distance)
    reportData$Ptime1	  <- with(reportData, time1/Time)
    reportData$Ptime2	  <- with(reportData, time2/Time)
    reportData$Ptime3	  <- with(reportData, time3/Time)
    reportData$Ptime4	  <- with(reportData, time4/Time)
    reportData$Ptime5	  <- with(reportData, time5/Time)
    reportData$Ptime6	  <- with(reportData, time6/Time)
    reportData$Ptime7	  <- with(reportData, time7/Time)
    reportData$Ptime8	  <- with(reportData, time8/Time)
    reportData$TPime0	  <- with(reportData, time0/Time)
    
    # 1. File "Premier_data_summary_2013.xlsx"
    
    # Tab "evaluation w.r.t. best operator"
    
    # Constants found in Excel spreadsheet formulas
    # define outside the 'for' loop
    potentialPro <- 77.8  # Potential Productivity (tn/hr) - Given?  Where does this come from?
    fuelEconOpt  <- 0.91  # Optimal Fuel economy - Given?  Where does this come from?
    fieldAvgOpt  <- 3.5   # Optimal field average (l/km) - Given?  Where does this come from?
    roadAvgOpt   <- 1.6   # Optimal road average (l/km) - Given?  Where does this come from?
    idleOptimal  <- 0.25  # used for Optimal delta Idle (l) - Given?  Where does this come from?
    avgLph       <- 48.59 # Avg l/hr, Note: Unit 2 14Nov
    
    # Cost Estimates:
    # define outside the 'for' loop
    sepDph  <- 500 # Separator Dollars per Hour  ($/hr)
    engDph  <- 500 # Engine    Dollars per Hour  ($/hr)
    fuelDpl <-   1 # Fuel      Dollars per Liter ($/l)
    
    # Time Opportunity match Leading
    
    # grain Productivity Table - calculated from raw data (CSV files)
    
    reportgrain <- summaryBy(grain ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$grain.sum
    
    reporttime <- summaryBy(Time ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$Time.sum
    
    reportprod3 <- summaryBy(Ptime3 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$Ptime3.mean
    reportprod4 <- summaryBy(Ptime4 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$Ptime4.mean
    reportprod5 <- summaryBy(Ptime5 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$Ptime5.mean
    reportprod  <- 100*(reportprod3 + reportprod4 + reportprod5)
    
    reportpower <- summaryBy(power5 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$power5.mean
    
    reportfuel <- summaryBy(fuelgrain ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$fuelgrain.mean
    
    gpTable <- data.frame(
      grain = reportgrain,
      time  = reporttime,
      prod  = reportprod,
      power = reportpower,
      fuel  = reportfuel
    )
    
    gpTable$avgTime <- with(gpTable, (time*prod/100)/3600)
    gpTable$avgProd <- with(gpTable, grain/avgTime)
    gpTable$maxProd <- max(gpTable$avgProd, na.rm = TRUE)
    gpTable$gnpSave <- with(gpTable, ifelse(avgProd == maxProd, NA, avgTime - grain/maxProd))
    gpTable$maxPowP <- 100*gpTable$power/summaryBy(maxpower ~ machinename, data = reportData, FUN = max, na.rm = TRUE)$maxpower.max # % max Power
    gpTable$optPowM <- 100 - gpTable$maxPowP # Opportunity (% Power to Max)
    gpTable$OptPowR <- 100 - 14 - gpTable$maxPowP # Opportunity (% Power to Rated) - where does 14 come from?
    gpTable$minOptR <- min(gpTable$OptPowR, na.rm = TRUE)
    gpTable$potProd <- with(gpTable, ifelse(OptPowR == minOptR, avgProd, ((OptPowR - minOptR)/100 + 1)*avgProd))
    gpTable$pruSave <- with(gpTable, avgTime - grain/potProd)
    gpTable$dProd   <- with(gpTable, avgTime - grain/potentialPro) # delta Tn/hr (%)
    gpTable$minFuel <- min(gpTable$fuel, na.rm = TRUE) # min Season Average Fuel economy
    gpTable$fuelPot <- with(gpTable, ifelse(fuel == minFuel, 0, (fuel - minFuel)*grain)) # fuel saving potential (l)
    gpTable$fuelOpt <- with(gpTable, (fuel - fuelEconOpt)*grain) # Optimal fuel saving potential (l)
    
    gnpTimeLml <- sum(gpTable$gnpSave, na.rm = TRUE) # (G9) grain productivity, Time Opportunity, match Leading (C51)
    pruTimeLml <- sum(gpTable$pruSave, na.rm = TRUE) # (J9) Power utilization , Time Opportunity, match Leading (C52)
    
    # Idle Time table - given in Excel - calculated from raw data (CSV files)
    # These are also in the "fdiTable" - so don't need this one (or remove from the other and reference this table)
    
    reportwaiting <- summaryBy(time2 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$time2.sum
    
    reportstation <- summaryBy(time3 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$time3.sum
    
    itTable <- data.frame(
      waiting = reportwaiting,
      station = reportstation
    )
    
    itTable$minWait  <- min(itTable$waiting, na.rm = TRUE)
    itTable$dWait    <- with(itTable, ifelse(waiting == minWait, NA, (waiting - minWait)/3600))
    itTable$minStat  <- min(itTable$station, na.rm = TRUE)
    itTable$dStat    <- with(itTable, ifelse(station == minStat, NA, (station - minStat)/3600))
    itTable$dWaitOpt <- itTable$waiting/3600
    itTable$dStatOpt <- itTable$station/3600
    itTable
    
    iwuTimeLml <- sum(itTable$dWait, na.rm = TRUE) # (D16)  Idle wating to UL , Time Opportunity, match Leading (C53)
    sulTimeLml <- sum(itTable$dStat, na.rm = TRUE) # (F16)  Stationary UL     , Time Opportunity, match Leading (C54)
    
    # Time Opportunity Optimal
    
    # All match optimal (Time Savings) Table
    
    gnpTimeOpt <- sum(gpTable$dProd, na.rm = TRUE)    # (H24)  grain productivity, Time Opportunity, Optimal (D51)
    pruTimeOpt <- 0.0                                 # (   )  Power utilization , Time Opportunity, Optimal (D52) - why 0?
    iwuTimeOpt <- sum(itTable$dWaitOpt, na.rm = TRUE) # (G16)  Idle wating to UL , Time Opportunity, Optimal (D53)
    sulTimeOpt <- sum(itTable$dStatOpt, na.rm = TRUE) # (H16)  Stationary UL     , Time Opportunity, Optimal (D54)
    
    # Fuel Opportunity match Leading
    
    # Liters/Tn grain Table
    
    hfeFuelLml <- sum(gpTable$fuelPot, na.rm = TRUE) # (H32)  Harvest fuel efficiency, Fuel Opportunity, match Leading (C59)
    
    # Field Transport Efficiency Table - calculated from raw data (CSV files)
    
    reportfieldAvg <- summaryBy(fuel7 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$fuel7.mean
    
    reportroadAvg <- summaryBy(fuel8 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)$fuel8.mean
    
    reportsumField <- summaryBy(distance7 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$distance7.sum
    
    reportsumRoad <- summaryBy(distance8 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$distance8.sum
    
    transTable <- data.frame(
      fieldAvg = reportfieldAvg,
      roadAvg = reportroadAvg,
      sumField = reportsumField,
      sumRoad = reportsumRoad
    )
    
    transTable$minField <- min(transTable$fieldAvg, na.rm = TRUE)
    transTable$dField   <- with(transTable, ifelse(fieldAvg == minField, NA, fieldAvg - minField)) # delta(best) field
    transTable$fieldSav <- with(transTable, dField * sumField) # savings potential field (l)
    transTable$fieldOpt <- with(transTable, sumField*(fieldAvg - fieldAvgOpt)) # Optimal savings potential field (l)
    
    transTable$minRoad <- min(transTable$roadAvg, na.rm = TRUE)
    transTable$dRoad   <- with(transTable, ifelse(roadAvg == minRoad, NA, roadAvg - minRoad)) # delta(best) road
    transTable$roadSav <- with(transTable, dRoad * sumRoad) # savings potential road (l)
    transTable$roadOpt <- with(transTable, sumRoad*(roadAvg - roadAvgOpt)) # Optimal savings potential road (l)
    
    # Fuel during idle Table + Idle waiting to UL Table + Stationary UL Table - calculated from raw data (CSV files)
    
    reportfuel <- summaryBy(fuel12 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$fuel12.sum
    
    reportidle <- summaryBy(time1 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$time1.sum
    
    # dicovered already used in itTable, so redundant - fix? (could just make one input summary statistics table)
    reportiwul <- summaryBy(time2 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$time2.sum
    
    # dicovered already used in itTable, so redundant - fix? (could just make one input summary statistics table)
    reportstat <- summaryBy(time3 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)$time3.sum
    
    fdiTable <- data.frame(
      fuel = reportfuel,
      idle = reportidle,
      iwul = reportiwul,
      stat = reportstat
    )
    
    fdiTable$minFuel    <- min(fdiTable$fuel, na.rm = TRUE)
    fdiTable$dIdle      <- with(fdiTable, ifelse(fuel == minFuel, NA, fuel - minFuel)) # Lag = Lead, delta Idle (l)
    fdiTable$dIdleOpt   <- idleOptimal * fdiTable$minFuel  # Optimal, delta Idle (l)
    fdiTable$iwulOpt    <- with(fdiTable, fuel*iwul/idle) # Idle wating to UL Optimal (l)
    fdiTable$miniwulOpt <- min(fdiTable$iwulOpt, na.rm = TRUE)
    fdiTable$iwulLL     <- with(fdiTable, ifelse(iwulOpt == miniwulOpt, NA, iwulOpt - miniwulOpt)) # Lag = Lead, delta Idle (l)
    fdiTable$sulFuel    <- fdiTable$stat * avgLph / 3600 # Stationary UL fuel (l)
    fdiTable$minsulFuel <- min(fdiTable$sulFuel, na.rm = TRUE)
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
    
    gnpTimeCostLml <- sepDph * gnpTimeLml # grain productivity, Time Cost Opportunity, Lag match Leading (E51)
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
    
    gnpTimeCostOpt <- sepDph * gnpTimeOpt # grain productivity, Time Cost Opportunity, Optimal (F51)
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
    
    newrow <- 
      c(toString(crops[j]),toString(customers[i]),gnpTimeLml, pruTimeLml, iwuTimeLml, sulTimeLml, totTimeLml,gnpTimeOpt, pruTimeOpt, iwuTimeOpt, sulTimeOpt, totTimeOpt,
        gnpTimeCostLml, pruTimeCostLml, iwuTimeCostLml, sulTimeCostLml, totTimeCostLml,gnpTimeCostOpt, pruTimeCostOpt, iwuTimeCostOpt, sulTimeCostOpt, totTimeCostOpt,
        hfeFuelLml, fteFuelLml, rteFuelLml, idtFuelLml, iwuFuelLml, sulFuelLml, totFuelLml,hfeFuelOpt, fteFuelOpt, rteFuelOpt, idtFuelOpt, iwuFuelOpt, sulFuelOpt, totFuelOpt,
        hfeFuelCostLml, fteFuelCostLml, rteFuelCostLml, idtFuelCostLml, iwuFuelCostLml, sulFuelCostLml, totFuelCostLml,hfeFuelCostOpt, fteFuelCostOpt, rteFuelCostOpt, idtFuelCostOpt, iwuFuelCostOpt, sulFuelCostOpt, totFuelCostOpt,
        totCostLml,totCostOpt)
    
    sumTable[rowNumber, ] <- newrow
    rowNumber <- rowNumber + 1
    
    },error = function(cond){
      message(paste("Error processing:", crops[j], "for customer", customers[i], sep = " "))
      message(cond)
      return(NA)
    })
  }
}

# eliminate NA rows, i.e. those >= 'rowNumber'
sumTable2 <- sumTable[1:(rowNumber - 1), ]
write.csv(sumTable2, "cost.csv", col.names = TRUE, row.names = FALSE)
rm(sumTable)
