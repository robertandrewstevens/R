# PerformanceMetricSummaryV1.0.R
# Robert A. Stevens, 1/29/15

# Changed all Optimum values to NA - except Power efficiency, where Optimum is always 100%
# More work to do to generalize estimates for all models and crops:  TBD 
# And commented out code only used for Optimum values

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


# Constants found in Excel spreadsheet formulas
#maxPower   <- 402   # Max Power (kW) - need look up table for each model (TBD - will provide later)
#ratedPower <- 405   # Rated Power (kW) - need look up table for each model (TBD - will provide later)

# Read and process data that was used for the calculations

library(doBy)

generate_fleet_productivity_report <- function(AllData){
  AllData <- within(AllData, {
    ratedpower    <- as.numeric(ratedpower)
    maxpower      <- as.numeric(maxpower)
    totalsephours <- as.numeric(totalsephours)
    distance45    <- as.numeric(distance45)
    distance6     <- as.numeric(distance6)
    distance7     <- as.numeric(distance7)
    distance8     <- as.numeric(distance8)
    time1         <- as.numeric(time1)
    time2         <- as.numeric(time2)
    time3         <- as.numeric(time3)
    time4         <- as.numeric(time4)
    time5         <- as.numeric(time5)
    time6         <- as.numeric(time6)
    time7         <- as.numeric(time7)
    time8         <- as.numeric(time8)
    time0         <- as.numeric(time0)
    speed45       <- as.numeric(speed45)
    area          <- as.numeric(area)
    grain         <- as.numeric(grain)
    moisture      <- as.numeric(moisture)
    feed4         <- as.numeric(feed4)
    feed5         <- as.numeric(feed5)
    fuelgrain     <- as.numeric(fuelgrain)
    fuel7         <- as.numeric(fuel7)
    fuel8         <- as.numeric(fuel8)
    fuel1         <- as.numeric(fuel1)
    fuel2         <- as.numeric(fuel2)
    fuel3         <- as.numeric(fuel3)
    fuel12        <- as.numeric(fuel12)
    power4        <- as.numeric(power4)
    power5        <- as.numeric(power5)
  })
  
  
  fields <- unique(AllData$field)
  
  N <- 1e4
  
  sumTable <- data.frame(model=rep(NA,N),field=rep(NA,N),
                         gnpWorst=rep(NA,N), gnpWorstMachine=rep(NA,N), preWorst=rep(NA,N), preWorstMachine=rep(NA,N), hspWorst=rep(NA,N), hspWorstMachine=rep(NA,N), hfeWorst=rep(NA,N), hfeWorstMachine=rep(NA,N), fteWorst=rep(NA,N), fteWorstMachine=rep(NA,N), idtFuelWorst=rep(NA,N), idtFuelWorstMachine=rep(NA,N), iwuFuelWorst=rep(NA,N), iwuFuelWorstMachine=rep(NA,N), sulFuelWorst=rep(NA,N), sulFuelWorstMachine=rep(NA,N), idtTimeWorst=rep(NA,N), idtTimeWorstMachine=rep(NA,N), iwuTimeWorst=rep(NA,N), iwuTimeWorstMachine=rep(NA,N), sulTimeWorst=rep(NA,N), sulTimeWorstMachine=rep(NA,N),
                         gnpLag=rep(NA,N)  , gnpLagMachine=rep(NA,N)  , preLag=rep(NA,N)  , preLagMachine=rep(NA,N)  , hspLag=rep(NA,N)  , hspLagMachine=rep(NA,N)  , hfeLag=rep(NA,N)  , hfeLagMachine=rep(NA,N)  , fteLag=rep(NA,N)  , fteLagMachine=rep(NA,N)  , idtFuelLag=rep(NA,N)  , idtFuelLagMachine=rep(NA,N)  , iwuFuelLag=rep(NA,N)  , iwuFuelLagMachine=rep(NA,N)  , sulFuelLag=rep(NA,N)  , sulFuelLagMachine=rep(NA,N)  , idtTimeLag=rep(NA,N)  , idtTimeLagMachine=rep(NA,N)  , iwuTimeLag=rep(NA,N)  , iwuTimeLagMachine=rep(NA,N)  , sulTimeLag=rep(NA,N)  , sulTimeLagMachine=rep(NA,N)  ,
                         gnpLead=rep(NA,N) , gnpLeadMachine=rep(NA,N) , preLead=rep(NA,N) , preLeadMachine=rep(NA,N) , hspLead=rep(NA,N) , hspLeadMachine=rep(NA,N) , hfeLead=rep(NA,N) , hfeLeadMachine=rep(NA,N) , fteLead=rep(NA,N) , fteLeadMachine=rep(NA,N) , idtFuelLead=rep(NA,N) , idtFuelLeadMachine=rep(NA,N) , iwuFuelLead=rep(NA,N) , iwuFuelLeadMachine=rep(NA,N) , sulFuelLead=rep(NA,N) , sulFuelLeadMachine=rep(NA,N) , idtTimeLead=rep(NA,N) , idtTimeLeadMachine=rep(NA,N) , iwuTimeLead=rep(NA,N) , iwuTimeLeadMachine=rep(NA,N) , sulTimeLead=rep(NA,N) , sulTimeLeadMachine=rep(NA,N) ,
                         gnpBest=rep(NA,N) , gnpBestMachine=rep(NA,N) , preBest=rep(NA,N) , preBestMachine=rep(NA,N) , hspBest=rep(NA,N) , hspBestMachine=rep(NA,N) , hfeBest=rep(NA,N) , hfeBestMachine=rep(NA,N) , fteBest=rep(NA,N) , fteBestMachine=rep(NA,N) , idtFuelBest=rep(NA,N) , idtFuelBestMachine=rep(NA,N) , iwuFuelBest=rep(NA,N) , iwuFuelBestMachine=rep(NA,N) , sulFuelBest=rep(NA,N) , sulFuelBestMachine=rep(NA,N) , idtTimeBest=rep(NA,N) , idtTimeBestMachine=rep(NA,N) , iwuTimeBest=rep(NA,N) , iwuTimeBestMachine=rep(NA,N) , sulTimeBest=rep(NA,N) , sulTimeBestMachine=rep(NA,N) ,
                         gnpOpt=rep(NA,N)                             , preOpt=rep(NA,N)                             , hspOpt=rep(NA,N)                             , hfeOpt=rep(NA,N)                             , fteOpt=rep(NA,N)                             , idtFuelOpt=rep(NA,N)                                 , iwuFuelOpt=rep(NA,N)                                 , sulFuelOpt=rep(NA,N)                                 , idtTimeOpt=rep(NA,N)                                 , iwuTimeOpt=rep(NA,N)                                 , sulTimeOpt=rep(NA,N)  ,
                         stringsAsFactors=TRUE)   
  
  rowNumber <- 1
  
  for(i in 1:length(fields)) {
    CustomerData <- AllData[AllData$field == fields[i],]
    
    models <- unique(CustomerData$model)
    currentCrop = unique(CustomerData$crop)[1]
    
    for(j in 1:length(models)){
      tryCatch({ hadoopData <- CustomerData[CustomerData$model == models[j],]
                 
                 hadoopData$Time     <- with(hadoopData, time1 + time2 + time3 + time4 + time5 + time6 + time7 + time8 + time0)
                 hadoopData$Distance <- with(hadoopData, distance45 + distance6 + distance7 + distance8)
                 hadoopData$PRate4   <- with(hadoopData, power4/feed4)
                 hadoopData$PRate5   <- with(hadoopData, power5/feed5 )
                 hadoopData$PDist45  <- with(hadoopData, distance45/Distance)
                 hadoopData$PDist6   <- with(hadoopData, distance6/Distance)
                 hadoopData$PDist7   <- with(hadoopData, distance7/Distance)
                 hadoopData$PDist8   <- with(hadoopData, distance8/Distance)
                 hadoopData$Ptime1	 <- with(hadoopData, time1/Time)
                 hadoopData$Ptime2	 <- with(hadoopData, time2/Time)
                 hadoopData$Ptime3	 <- with(hadoopData, time3/Time)
                 hadoopData$Ptime4	 <- with(hadoopData, time4/Time)
                 hadoopData$Ptime5	 <- with(hadoopData, time5/Time)
                 hadoopData$Ptime6	 <- with(hadoopData, time6/Time)
                 hadoopData$Ptime7	 <- with(hadoopData, time7/Time)
                 hadoopData$Ptime8	 <- with(hadoopData, time8/Time)
                 hadoopData$TPime0	 <- with(hadoopData, time0/Time)
                 
                 hadoopData <- do.call(data.frame,lapply(hadoopData, function(x) replace(x, is.infinite(x),NA)))
                 
                 
                 minSepHr     <- 1     # minimum Separator Hours to use in calculations 
                 minDist      <- 8     # minimum Distance (km) to use in calculations:  1 hr x 5 mph x 1.6 km/mi = 8 km
                 
                 PgfData <- subset(hadoopData, totalsephours >= minSepHr & Distance >= minDist) # now use the same subset for all calcs!
                 
                 if(length(unique(PgfData$machinename)) < 2) {
                   next()
                 }

                 # grain Productivity (Tn/hr)
                 gnp <- getParamStats(PgfData, "feed5", machinename, inverted=FALSE)
                 
                 # Power efficiency (% Power)
                 ratedPower <- summaryBy(ratedpower~machinename, data=hadoopData, FUN=max, na.rm = TRUE)$ratedpower.max
                 
                 Pgfpower5min <- summaryBy(power5~machinename, data=PgfData, FUN=min, na.rm = TRUE)
                 Pgfpower5min$power5.min <- Pgfpower5min$power5.min / ratedPower
                 
                 Pgfpower5max <- summaryBy(power5~machinename, data=PgfData, FUN=max, na.rm = TRUE)
                 Pgfpower5max$power5.max <- Pgfpower5max$power5.max/ratedPower
                 
                 Pgfpower5avg <- summaryBy(power5~machinename, data=PgfData, FUN=mean, na.rm = TRUE)
                 Pgfpower5avg$power5.mean <- Pgfpower5avg$power5.mean/ratedPower
                 
                 summaryData <- merge(merge(Pgfpower5min, Pgfpower5avg, by = 'machinename'), Pgfpower5max, by = 'machinename')
                 
                 pre <- getParamStats(PgfData, "power5", machinename, inverted=FALSE, scale=100, summaryData=summaryData)
                 
                 # Harvest spec. power (Kw/tn/hr)
                 hsp <- getParamStats(PgfData, "PRate5", machinename, inverted=TRUE)
                 
                 # Higher Quality of Job Done
                 
                 # Harvest fuel efficiency (l/Tn)
                 hfe <- getParamStats(PgfData, "fuelgrain", machinename, inverted=TRUE)

                 # Field Transport Eff (l/km)
                 fte <- getParamStats(PgfData, "fuel7", machinename, inverted=TRUE)
                 
                 # Minimize Unproductive fuel
                 
                 # Idle time (l/day)
                 idtFuel <- getParamStats(PgfData, "fuel1", machinename, inverted=TRUE)
                                
                 # Waiting to unload (l/day)
                 iwuFuel <- getParamStats(PgfData, "fuel2", machinename, inverted=TRUE)
                                
                 # Unloading while stationary (l/day)
                 sulFuel <- getParamStats(PgfData, "fuel3", machinename, inverted=TRUE)
                                
                 # Minimize Unproductive time
                 
                 # Idle time (hrs)
                 idtTime <- getParamStats(PgfData, "time1", machinename, inverted=TRUE, scale=1/3600)
                 
                 # Waiting to unload (hrs)
                 iwuTime <- getParamStats(PgfData, "time2", machinename, inverted=TRUE, scale=1/3600)
                 
                 # Unloading while stationary (hrs)
                 sulTime <- getParamStats(PgfData, "time3", machinename, inverted=TRUE, scale=1/3600)
                 
                 # assign Optimum values depending on metic, model and crop
                 # Columns for Optimum value "Look Up Table" (data.frame)
                 modelCol   <- c(rep("S670", 5), rep("S680", 5), rep("S690", 5))
                 cropCol    <- c(rep(c("Barley", "Canola", "Corn", "Soybeans", "Wheat"), 3))
                 gnpCol     <- c(32, 25, 85, 28, 34, 35, 27, 90, 37, 36, 36, 29, 100, 40, 37)
                 preCol     <- c(97, 97, 97, 97, 97, 97, 97, 97, 97, 97, 97, 97,  97, 97, 97)
                 hspCol     <- c(7.5, 9.8, 2.5, 8.5, 4.4, 9.5, 10.0, 3.0, 8.5, 8.5, 9.5, 10.0, 3.0, 8.5, 9.0)
                 hfeCol     <- c(2.4, 2.6, 0.8, 2.5, 1.3, 3.0,  3.0, 1.0, 2.5, 2.4, 3.0,  4.0, 1.0, 2.5, 2.7)
                 fteCol     <- c(1.7, 1.7, 1.7, 1.7, 1.7, 1.9,  1.9, 1.9, 1.9, 1.9, 2.2,  2.2, 2.2, 2.2, 2.2)
                 rteCol     <- c(0.8, 0.8, 0.8, 0.8, 0.8, 0.9,  0.9, 0.9, 0.9, 0.9, 1.0,  1.0, 1.0, 1.0, 1.0)
                 gsaCol     <- rep(NA, 15)
                 gqlCol     <- rep(NA, 15)
                 idtFuelCol <- c(0.70, 0.70, 0.70, 0.70, 0.70, 1.40, 1.40, 1.40, 1.40, 1.40, 1.40, 1.40, 1.40, 1.40, 1.40)
                 iwuFuelCol <- c(0.06, 0.06, 0.06, 0.06, 0.06, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07, 0.07)
                 sulFuelCol <- c(0.70, 0.70, 0.70, 0.70, 0.70, 0.90, 0.90, 0.90, 0.90, 0.90, 0.90, 0.90, 0.90, 0.90, 0.90)
                 idtTimeCol <- c(0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06, 0.06)
                 iwuTimeCol <- c(0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00, 0.00)
                 sulTimeCol <- c(0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03, 0.03)
                 
                 optLUT <- data.frame(modelCol, cropCol, gnpCol, preCol, hspCol, hfeCol, fteCol, rteCol, gsaCol, gqlCol, 
                                      idtFuelCol, iwuFuelCol, sulFuelCol, idtTimeCol, iwuTimeCol, sulTimeCol)
                 
                 model <- factor(unique(with(PgfData, model)), levels=c("S670", "S680","S690"))
                                
                 # Assign optimal values
                 gnpOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "gnpCol"]
                 preOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "preCol"]
                 hspOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "hspCol"]
                 hfeOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "hfeCol"]
                 fteOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "fteCol"]
                 rteOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "rteCol"]
                 gsaOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "gsaCol"]
                 gqlOpt     <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "gqlCol"]
                 idtFuelOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "idtFuelCol"]
                 iwuFuelOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "iwuFuelCol"]
                 sulFuelOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "sulFuelCol"]
                 idtTimeOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "idtTimeCol"]
                 iwuTimeOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "iwuTimeCol"]
                 sulTimeOpt <- optLUT[optLUT$modelCol == model & optLUT$cropCol == currentCrop, "sulTimeCol"]
                 
                 newrow <- 
                   c(toString(models[j]),toString(fields[i]),
                     gnp$worst, toString(gnp$worstMachine), pre$worst, toString(pre$worstMachine), hsp$worst, toString(hsp$worstMachine), hfe$worst, toString(hfe$worstMachine), fte$worst, toString(fte$worstMachine), idtFuel$worst, toString(idtFuel$worstMachine), iwuFuel$worst, toString(iwuFuel$worstMachine), sulFuel$worst, toString(sulFuel$worstMachine),  idtTime$worst, toString(idtTime$worstMachine), iwuTime$worst, toString(iwuTime$worstMachine), sulTime$worst, toString(sulTime$worstMachine),
                     gnp$lag  , toString(gnp$lagMachine)  , pre$lag  , toString(pre$lagMachine)  , hsp$lag  , toString(hsp$lagMachine)  , hfe$lag  , toString(hfe$lagMachine)  , fte$lag  , toString(fte$lagMachine)  , idtFuel$lag  , toString(idtFuel$lagMachine)  , iwuFuel$lag  , toString(iwuFuel$lagMachine)  , sulFuel$lag  , toString(sulFuel$lagMachine)  ,  idtTime$lag  , toString(idtTime$lagMachine)  , iwuTime$lag  , toString(iwuTime$lagMachine)  , sulTime$lag  , toString(sulTime$lagMachine)  ,
                     gnp$lead , toString(gnp$leadMachine) , pre$lead , toString(pre$leadMachine) , hsp$lead , toString(hsp$leadMachine) , hfe$lead , toString(hfe$leadMachine) , fte$lead , toString(fte$leadMachine) , idtFuel$lead , toString(idtFuel$leadMachine) , iwuFuel$lead , toString(iwuFuel$leadMachine) , sulFuel$lead , toString(sulFuel$leadMachine) ,  idtTime$lead , toString(idtTime$leadMachine) , iwuTime$lead , toString(iwuTime$leadMachine) , sulTime$lead , toString(sulTime$leadMachine) ,
                     gnp$best , toString(gnp$bestMachine) , pre$best , toString(pre$bestMachine) , hsp$best , toString(hsp$bestMachine) , hfe$best , toString(hfe$bestMachine) , fte$best , toString(fte$bestMachine) , idtFuel$best , toString(idtFuel$bestMachine) , iwuFuel$best , toString(iwuFuel$bestMachine) , sulFuel$best , toString(sulFuel$bestMachine) ,  idtTime$best , toString(idtTime$bestMachine) , iwuTime$best , toString(iwuTime$bestMachine) , sulTime$best , toString(sulTime$bestMachine) ,
                     if(length(gnpOpt) > 0) gnpOpt else NA, if(length(preOpt) > 0) preOpt else NA, if(length(hspOpt) > 0) hspOpt else NA, if(length(hfeOpt) > 0) hfeOpt else NA, if(length(fteOpt) > 0) fteOpt else NA, if(length(idtFuelOpt) > 0) idtFuelOpt else NA, if(length(iwuFuelOpt) > 0) iwuFuelOpt else NA, if(length(sulFuelOpt) > 0) sulFuelOpt else NA,  if(length(idtTimeOpt) > 0) idtTimeOpt else NA, if(length(iwuTimeOpt) > 0) iwuTimeOpt else NA, if(length(sulTimeOpt) > 0) sulTimeOpt else NA);
                 
                 sumTable[rowNumber, ] <- newrow
                 rowNumber <- rowNumber + 1
                 
      },error = function(cond){
        message(paste("Error processing:",models[j],"for customer",fields[i],sep=" "))
        message(cond)
        return(NA)
      })
    }
  }
  # eliminate NA rows, i.e. those >= 'rowNumber'
  sumTable2 <- sumTable[1:(rowNumber - 1), ]
  rm(sumTable)
  return(sumTable2)
}

getParamStats <- function(data, param, machinename, inverted, scale, summaryData){
  if(!hasArg(summaryData)){
    summaryData <- merge(summaryBy(as.formula(paste(param, "~ machinename")), data = data, FUN = function(x) {min (x, na.rm = TRUE)}, fun.names='min'),
                         summaryBy(as.formula(paste(param, "~ machinename")), data = data, FUN = function(x) {mean(x, na.rm = TRUE)}, fun.names='mean'),
                         by = 'machinename')
    summaryData <- merge(summaryData,
                         summaryBy(as.formula(paste(param, "~ machinename")), data = data, FUN = function(x) {max (x, na.rm = TRUE)}, fun.names='max'),
                         by = 'machinename')
  }
  
  paramMin = paste(param, ".min", sep="")
  paramMean = paste(param, ".mean", sep="")
  paramMax = paste(param, ".max", sep="")
  
  
  minRow <- summaryData[summaryData[,paramMin] == min(summaryData[,paramMin]),][1,]
  minAvgRow <- summaryData[summaryData[,paramMean] == min(summaryData[,paramMean]),][1,]
  maxAvgRow <- summaryData[summaryData[,paramMean] == max(summaryData[,paramMean]),][1,]
  maxRow <- summaryData[summaryData[,paramMax] == max(summaryData[,paramMax]),][1,]
  
  result = list()
  
  if(!inverted){
    result$worst <- minRow[,paramMin]
    result$worstMachine <- minRow$machinename
    
    result$lag <- minAvgRow[,paramMean]
    result$lagMachine <- minAvgRow$machinename
    
    result$lead <- maxAvgRow[,paramMean]
    result$leadMachine <- maxAvgRow$machinename
    
    result$best <- maxRow[,paramMax]
    result$bestMachine <- maxRow$machinename
  } else {
    result$worst <- maxRow[,paramMax]
    result$worstMachine <- maxRow$machinename
    
    result$lag <- maxAvgRow[,paramMean]
    result$lagMachine <- maxAvgRow$machinename
    
    result$lead <- minAvgRow[,paramMean]
    result$leadMachine <- minAvgRow$machinename
    
    result$best <- minRow[,paramMin]
    result$bestMachine <- minRow$machinename
  }
  
  if(hasArg(scale)){
    result$worst <- scale * result$worst
    result$lag <- scale * result$lag
    result$lead <- scale * result$lead
    result$best <- scale * result$best
  }
  
  return(result)
}
