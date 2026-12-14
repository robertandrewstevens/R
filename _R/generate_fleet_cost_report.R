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

generate_fleet_cost_report <- function(AllData){
  #str(AllData) # lots of numeric variables are "chr", not "num" - coerced later?
  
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
    time0         <- as.numeric(time0)
    time1         <- as.numeric(time1)
    time2         <- as.numeric(time2)
    time3         <- as.numeric(time3)
    time4         <- as.numeric(time4)
    time5         <- as.numeric(time5)
    time6         <- as.numeric(time6)
    time7         <- as.numeric(time7)
    time8         <- as.numeric(time8)
  })
  
  #str(AllData)
  
  AllData[mapply(is.infinite, AllData)] # just checking for "Inf" values
  
  fields <- unique(AllData$field)
  fields
  
  N <- 1e4
  
  # should be able to avoid this or at least define a data.frame with NULL values then add to it
  sumTable <- data.frame(model = rep(NA, N), field = rep(NA, N),
                         gnpTimeLml = rep(NA, N), gnpTimeLmlMachine = rep(NA, N), gnpTimeOpt = rep(NA, N), gnpTimeCostLml = rep(NA, N), gnpTimeCostOpt = rep(NA, N),
                         pruTimeLml = rep(NA, N), pruTimeLmlMachine = rep(NA, N), pruTimeOpt = rep(NA, N), pruTimeCostLml = rep(NA, N), pruTimeCostOpt = rep(NA, N),
                         iwuTimeLml = rep(NA, N), iwuTimeLmlMachine = rep(NA, N), iwuTimeOpt = rep(NA, N), iwuTimeCostLml = rep(NA, N), iwuTimeCostOpt = rep(NA, N),
                         sulTimeLml = rep(NA, N), sulTimeLmlMachine = rep(NA, N), sulTimeOpt = rep(NA, N), sulTimeCostLml = rep(NA, N), sulTimeCostOpt = rep(NA, N),
                         totTimeLml = rep(NA, N),                                 totTimeOpt = rep(NA, N), totTimeCostLml = rep(NA, N), totTimeCostOpt = rep(NA, N),
                         hfeFuelLml = rep(NA, N), hfeFuelLmlMachine = rep(NA, N), hfeFuelOpt = rep(NA, N), hfeFuelCostLml = rep(NA, N), hfeFuelCostOpt = rep(NA, N),
                         fteFuelLml = rep(NA, N), fteFuelLmlMachine = rep(NA, N), fteFuelOpt = rep(NA, N), fteFuelCostLml = rep(NA, N), fteFuelCostOpt = rep(NA, N),
                         rteFuelLml = rep(NA, N), rteFuelLmlMachine = rep(NA, N), rteFuelOpt = rep(NA, N), rteFuelCostLml = rep(NA, N), rteFuelCostOpt = rep(NA, N),
                         idtFuelLml = rep(NA, N), idtFuelLmlMachine = rep(NA, N), idtFuelOpt = rep(NA, N), idtFuelCostLml = rep(NA, N), idtFuelCostOpt = rep(NA, N),
                         iwuFuelLml = rep(NA, N), iwuFuelLmlMachine = rep(NA, N), iwuFuelOpt = rep(NA, N), iwuFuelCostLml = rep(NA, N), iwuFuelCostOpt = rep(NA, N),
                         sulFuelLml = rep(NA, N), sulFuelLmlMachine = rep(NA, N), sulFuelOpt = rep(NA, N), sulFuelCostLml = rep(NA, N), sulFuelCostOpt = rep(NA, N),
                         totFuelLml = rep(NA, N),                                 totFuelOpt = rep(NA, N), totFuelCostLml = rep(NA, N), totFuelCostOpt = rep(NA, N),
                         totCostLml = rep(NA, N),                                 totCostOpt = rep(NA, N), fuelDpl        = rep(NA, N),
                         stringsAsFactors = TRUE)
  
  rowNumber <- 1
  
  for(i in 1:length(fields)) {
    
    CustomerData <- subset(AllData, field == fields[i])
    region <- CustomerData$region[1]
    models <- unique(CustomerData$model)
    
    for(j in 1:length(models)) {
      tryCatch({hadoopData <- subset(CustomerData, model == models[j])
      
      # these 'with' statements should be done once outside of the 'for' loop
      hadoopData$Time     <- with(hadoopData, time1 + time2 + time3 + time4 + time5 + time6 + time7 + time8 + time0)
      hadoopData$Distance <- with(hadoopData, distance45 + distance6 + distance7 + distance8)
      hadoopData$PRate4   <- with(hadoopData, power4/feed4)
      hadoopData$PRate5   <- with(hadoopData, power5/feed5 )
      hadoopData$PDist45  <- with(hadoopData, distance45/Distance)
      hadoopData$PDist6   <- with(hadoopData, distance6/Distance)
      hadoopData$PDist7   <- with(hadoopData, distance7/Distance)
      hadoopData$PDist8    <- with(hadoopData, distance8/Distance)
      hadoopData$Ptime1	  <- with(hadoopData, time1/Time)
      hadoopData$Ptime2	  <- with(hadoopData, time2/Time)
      hadoopData$Ptime3	  <- with(hadoopData, time3/Time)
      hadoopData$Ptime4	  <- with(hadoopData, time4/Time)
      hadoopData$Ptime5	  <- with(hadoopData, time5/Time)
      hadoopData$Ptime6	  <- with(hadoopData, time6/Time)
      hadoopData$Ptime7	  <- with(hadoopData, time7/Time)
      hadoopData$Ptime8	  <- with(hadoopData, time8/Time)
      hadoopData$TPime0	  <- with(hadoopData, time0/Time)
      
      fuelDplCalculator <- function(region){
        val <- 1
        if(region == "R2"){
          val <- 1.5
        }
        val
      }
      
      # 1. File "Premier_data_summary_2013.xlsx"
      
      # Tab "evaluation w.r.t. best operator"
      
      # Constants found in Excel spreadsheet formulas
      # define outside the 'for' loop
      potentialPro <- 77.8  # Potential Productivity (tn/hr) - Given?  Where does this come from?
      fuelEconOpt  <- 0.91  # Optimal Fuel economy - Given?  Where does this come from?
      fieldAvgOpt  <- 2.0   # Optimal field average (l/km) - Given?  Where does this come from?
      roadAvgOpt   <- 1.6   # Optimal road average (l/km) - Given?  Where does this come from?
      idleOptimal  <- 0.25  # used for Optimal delta Idle (l) - Given?  Where does this come from?
      avgLph       <- 48.59 # Avg l/hr, Note: Unit 2 14Nov
      minSepHr     <- 1     # minimum Separator Hours to use in calculations 
      minDist      <- 8     # minimum Distance (km) to use in calculations:  1 hr x 5 mph x 1.6 km/mi = 8 km
      sph          <- 60^2  # Seconds Per Hour
      opf          <- 14    # Optimal Power Factor - where does 14 come from?
      
      # Cost Estimates:
      # define outside the 'for' loop
      sepDph  <- 500 # Separator Dollars per Hour  ($/hr)
      engDph  <- 500 # Engine    Dollars per Hour  ($/hr)
      fuelDpl <- fuelDplCalculator(region) # Fuel      Dollars per Liter ($/l)
      
      # Time Opportunity match Leading
      
      # grain Productivity Table - calculated from raw data (CSV files)
      reportData <- subset(hadoopData, totalsephours >= minSepHr & Distance >= minDist) # now use the same subset for all calcs!
      
      if(length(unique(reportData$machinename)) < 2) {
        next()
      }
      
      reportprod <- Reduce(function(x, y) merge(x, y, by = 'machinename'),
                           list(summaryBy(Ptime3 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE),
                                summaryBy(Ptime4 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE),
                                summaryBy(Ptime5 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)))
      
      reportprod$prod <- with(reportprod, 100*(Ptime3.mean + Ptime4.mean + Ptime5.mean))
      
      gpTable <- Reduce(function(x, y) merge(x, y, by = 'machinename'),
                           list(summaryBy(grain ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                                summaryBy(Time ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                                reportprod[,c('machinename', 'prod')],
                                summaryBy(power5 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE),
                                summaryBy(fuelgrain ~ machinename, data = reportData, FUN = mean, na.rm = TRUE)))
      
      colnames(gpTable) <- c("machinename", "grain", "time", "prod", "power", "fuel")
      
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
      
      gnpTimeLmlMachine <- gpTable[is.na(gpTable$gnpSave),"machinename"][1]
      pruTimeLmlMachine <- gpTable[gpTable$pruSave == max(gpTable$pruSave),"machinename"][1]
      
      # Idle Time table - given in Excel - calculated from raw data (CSV files)
      # These are also in the "fdiTable" - so don't need this one (or remove from the other and reference this table)
      
      
      itTable <- merge(summaryBy(time2 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                       summaryBy(time3 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                       by = 'machinename')
      
      colnames(itTable) <- c("machinename", "waiting", "station")
      
      itTable$minWait  <- min(itTable$waiting, na.rm = TRUE)
      itTable$dWait    <- with(itTable, ifelse(waiting == minWait, NA, (waiting - minWait)/3600))
      itTable$minStat  <- min(itTable$station, na.rm = TRUE)
      itTable$dStat    <- with(itTable, ifelse(station == minStat, NA, (station - minStat)/3600))
      itTable$dWaitOpt <- itTable$waiting/3600
      itTable$dStatOpt <- itTable$station/3600
      itTable
      
      iwuTimeLml <- sum(itTable$dWait, na.rm = TRUE) # (D16)  Idle wating to UL , Time Opportunity, match Leading (C53)
      sulTimeLml <- sum(itTable$dStat, na.rm = TRUE) # (F16)  Stationary UL     , Time Opportunity, match Leading (C54)
      
      iwuTimeLmlMachine <- itTable[is.na(itTable$dWait), "machinename"][1]
      sulTimeLmlMachine <- itTable[is.na(itTable$dStat), "machinename"][1]
      
      # Time Opportunity Optimal
      
      # All match optimal (Time Savings) Table
      
      gnpTimeOpt <- sum(gpTable$dProd, na.rm = TRUE)    # (H24)  grain productivity, Time Opportunity, Optimal (D51)
      pruTimeOpt <- 0.0                                 # (   )  Power utilization , Time Opportunity, Optimal (D52) - why 0?
      iwuTimeOpt <- sum(itTable$dWaitOpt, na.rm = TRUE) # (G16)  Idle wating to UL , Time Opportunity, Optimal (D53)
      sulTimeOpt <- sum(itTable$dStatOpt, na.rm = TRUE) # (H16)  Stationary UL     , Time Opportunity, Optimal (D54)
      
      # Fuel Opportunity match Leading
      
      # Liters/Tn grain Table
      
      hfeFuelLml <- sum(gpTable$fuelPot, na.rm = TRUE) # (H32)  Harvest fuel efficiency, Fuel Opportunity, match Leading (C59)
      hfeFuelLmlMachine <- gpTable[gpTable$fuelPot == min(gpTable$fuelPot), "machinename"][1]
      
      # Field Transport Efficiency Table - calculated from raw data (CSV files)
      
      transTable <- Reduce(function(x, y) merge(x, y, by = 'machinename'),
                        list(summaryBy(fuel7 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE),
                             summaryBy(fuel8 ~ machinename, data = reportData, FUN = mean, na.rm = TRUE),
                             summaryBy(distance7 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                             summaryBy(distance8 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)))
      
      colnames(transTable) <- c("machinename", "fieldAvg", "roadAvg", "sumField", "sumRoad")
      
      transTable$minField <- min(transTable$fieldAvg, na.rm = TRUE)
      transTable$dField   <- with(transTable, ifelse(fieldAvg == minField, NA, fieldAvg - minField)) # delta(best) field
      transTable$fieldSav <- with(transTable, dField * sumField) # savings potential field (l)
      transTable$fieldOpt <- with(transTable, sumField*(fieldAvg - fieldAvgOpt)) # Optimal savings potential field (l)
      
      transTable$minRoad <- min(transTable$roadAvg, na.rm = TRUE)
      transTable$dRoad   <- with(transTable, ifelse(roadAvg == minRoad, NA, roadAvg - minRoad)) # delta(best) road
      transTable$roadSav <- with(transTable, dRoad * sumRoad) # savings potential road (l)
      transTable$roadOpt <- with(transTable, sumRoad*(roadAvg - roadAvgOpt)) # Optimal savings potential road (l)
      
      # Fuel during idle Table + Idle waiting to UL Table + Stationary UL Table - calculated from raw data (CSV files)
      
      
      fdiTable <- Reduce(function(x, y) merge(x, y, by = 'machinename'),
                           list(summaryBy(fuel12 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                                summaryBy(time1 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                                summaryBy(time2 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE),
                                summaryBy(time3 ~ machinename, data = reportData, FUN = sum, na.rm = TRUE)))
      
      colnames(fdiTable) <- c("machinename", "fuel", "idle", "iwul", "stat")
      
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
      
      fteFuelLmlMachine <- transTable[is.na(transTable$fieldSav), "machinename"][1]
      rteFuelLmlMachine <- transTable[is.na(transTable$roadSav),  "machinename"][1]
      idtFuelLmlMachine <- fdiTable[is.na(fdiTable$dIdle),        "machinename"][1]
      iwuFuelLmlMachine <- fdiTable[is.na(fdiTable$iwulLL),       "machinename"][1]
      sulFuelLmlMachine <- fdiTable[is.na(fdiTable$sulLL),        "machinename"][1]
      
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
      if(is.infinite(gnpTimeLml)) gnpTimeLml = 0
      if(is.infinite(pruTimeLml)) pruTimeLml = 0
      if(is.infinite(iwuTimeLml)) iwuTimeLml = 0
      if(is.infinite(sulTimeLml)) sulTimeLml = 0
      
      if(is.infinite(gnpTimeOpt)) gnpTimeOpt = 0
      if(is.infinite(pruTimeOpt)) pruTimeOpt = 0
      if(is.infinite(iwuTimeOpt)) iwuTimeOpt = 0
      if(is.infinite(sulTimeOpt)) sulTimeOpt = 0
      
      if(is.infinite(hfeFuelLml)) hfeFuelLml = 0
      if(is.infinite(fteFuelLml)) fteFuelLml = 0
      if(is.infinite(rteFuelLml)) rteFuelLml = 0
      if(is.infinite(idtFuelLml)) idtFuelLml = 0
      if(is.infinite(iwuFuelLml)) iwuFuelLml = 0
      if(is.infinite(sulFuelLml)) sulFuelLml = 0
      
      if(is.infinite(hfeFuelOpt)) hfeFuelOpt = 0
      if(is.infinite(fteFuelOpt)) fteFuelOpt = 0
      if(is.infinite(rteFuelOpt)) rteFuelOpt = 0
      if(is.infinite(idtFuelOpt)) idtFuelOpt = 0
      if(is.infinite(iwuFuelOpt)) iwuFuelOpt = 0
      if(is.infinite(sulFuelOpt)) sulFuelOpt = 0
      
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
        c(toString(models[j]),toString(fields[i]),
          gnpTimeLml, gnpTimeLmlMachine, gnpTimeOpt, gnpTimeCostLml, gnpTimeCostOpt,
          pruTimeLml, pruTimeLmlMachine, pruTimeOpt, pruTimeCostLml, pruTimeCostOpt,
          iwuTimeLml, iwuTimeLmlMachine, iwuTimeOpt, iwuTimeCostLml, iwuTimeCostOpt,
          sulTimeLml, sulTimeLmlMachine, sulTimeOpt, sulTimeCostLml, sulTimeCostOpt,
          totTimeLml,                    totTimeOpt, totTimeCostLml, totTimeCostOpt,
          hfeFuelLml, hfeFuelLmlMachine, hfeFuelOpt, hfeFuelCostLml, hfeFuelCostOpt,
          fteFuelLml, fteFuelLmlMachine, fteFuelOpt, fteFuelCostLml, fteFuelCostOpt,
          rteFuelLml, rteFuelLmlMachine, rteFuelOpt, rteFuelCostLml, rteFuelCostOpt,
          idtFuelLml, idtFuelLmlMachine, idtFuelOpt, idtFuelCostLml, idtFuelCostOpt,
          iwuFuelLml, iwuFuelLmlMachine, iwuFuelOpt, iwuFuelCostLml, iwuFuelCostOpt,
          sulFuelLml, sulFuelLmlMachine, sulFuelOpt, sulFuelCostLml, sulFuelCostOpt,
          totFuelLml,                    totFuelOpt, totFuelCostLml, totFuelCostOpt,
          totCostLml,                    totCostOpt, fuelDpl
          )
      
      sumTable[rowNumber, ] <- newrow
      rowNumber <- rowNumber + 1
      
      },error = function(cond){
        #message(paste("Error processing:", models[j], "for customer", fields[i], sep = " "))
        #message(cond)
        return(NA)
      })
    }
  }
  
  # eliminate NA rows, i.e. those >= 'rowNumber'
  if(rowNumber == 1){
    sumTable2 <- sumTable[FALSE,]
  } else {
    sumTable2 <- sumTable[1:(rowNumber - 1),]
  }
  return(sumTable2)
}
