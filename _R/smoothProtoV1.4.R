# smoothProtoV1.4.R
# Robert A. Stevens
# 08/10/15
# Purpose: Prototype times series plots with loess for Tableau implementation
#          using Befort &/or Premier fleets

# Revisions:
# 1. Created time series plots adjusted for time zone
# 2. Added adjustable lowes span value (e.g. 0.25)
# 3. Determined whether to predict all points (if no gaps) vs. a range of points (if gaps)

# TO DO:
# 1. create plots 1 for each day x # of days (after time zone adjustment)
# 2. create plots 1 for each week x # of weeks - breaks for each day
# 3. create plots 1 for each month x # months - breaks for each week and day?
# 4. create plots 1 for entire season - breaks for each month, week and day?
# 5. repeat for each combine in fleet
# 6. then show each combine side-by-side (smoothed lines only - no dots?)


library(RODBC)
library(ggplot2)
library(plyr) # for 'arrange' function to sort dataframe
library(zoo) # for 'rollapply' function


conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# define crop families
Barley   <- c( 2, 43, 44, 45)      
Canola	 <- c( 3, 17, 37, 38)			
Corn	   <- c( 4, 41)					
Soybeans <- c(23)						
Wheat	   <- c(26, 27, 28, 29, 30, 31, 32)
Popcorn  <- c(15, 16, 42) # (yellow, white), mainly S680
Oats     <- c(12, 40) # (Euro, Oats), mainly S680
Sunflow  <- c(24, 25, 34, 35) # (Oil, E Ind, E Oil), mainly S670
EdiBeans <- c( 5,  8, 11, 47) # Lentils/Navy Beans/Lupins, mainly S680

# define functions

# R4 combines
# 1H0S670SJD0765148 Befort #8
# 1H0S670SCD0765161 Befort #14
# 1H0S670SPD0765146 Befort #6
# 1H0S670SVE0765266 Befort #15
# 1H0S670SCE0765601 Befort #16

Befort <- sqlQuery(conn, 
                   "SELECT *
                    FROM   wds_full_processed_output
                    WHERE  serialnumber IN ('1H0S670SJD0765148', '1H0S670SCD0765161', '1H0S670SPD0765146',
                                            '1H0S670SVE0765266', '1H0S670SCE0765601')", believeNRows = FALSE)

#fileData <- allData # select whenever need to restart with original data (so don't have to re-read it from db)
dim(Befort) # 4,969,914 records & 124 variables on 5/19/15 & 5/22/15

Befort$model <- with(Befort, substr(serialnumber, 4, 7))

Befort$crop <- rep(NA, length(Befort$hmcid))
Befort$crop[Befort$hmcid %in% Barley  ] <- "Barley"
Befort$crop[Befort$hmcid %in% Canola  ] <- "Canola"
Befort$crop[Befort$hmcid %in% Corn    ] <- "Corn"
Befort$crop[Befort$hmcid %in% Soybeans] <- "Soybeans"
Befort$crop[Befort$hmcid %in% Wheat   ] <- "Wheat"
Befort$crop[Befort$hmcid %in% Popcorn ] <- "Popcorn"
Befort$crop[Befort$hmcid %in% Oats    ] <- "Oats"
Befort$crop[Befort$hmcid %in% Sunflow ] <- "Sunflow"
Befort$crop[Befort$hmcid %in% EdiBeans] <- "EdiBeans"

Befort <- Befort[Befort$gpsy != 2048, ] # removes 32 bad dates

# might have to add logic to increment Min, Hour, Day if encounter 59.5 or 59.75 and round up - truncate for now
Befort$gpss2 <- trunc(Befort$gpss)

# create DateTime and Date

Befort$DateTime <-with(Befort, .POSIXct(ISOdatetime(gpsy, gpsm, gpsd, gpsh, gpsmi, gpss, tz = "GMT"), tz = "America/Chicago"))

Befort <- arrange(Befort, DateTime) # Sort by DateTime (just to make sure in order)

Befort$Date <- as.Date(Befort$DateTime,  tz = "America/Chicago")
class(Befort$Date) # check

Befort$Date2 <- as.character(Befort$Date,  tz = "America/Chicago")
class(Befort$Date2) # check

compareTable <- with(Befort, table(Date, Date2, useNA = "ifany")) # check
sum(diag(compareTable))
with(Befort, length(Date)) # match

Befort$field <- as.character(Befort$field) # change from factor to character

Befort6 <- subset(Befort, serialnumber == "1H0S670SPD0765146")
Befort20140703 <- subset(Befort, Date2 == "2014-07-03") # for testing
Befort620140703 <- subset(Befort6, Date2 == "2014-07-03") # for testing

with(Befort6, table(Date2))
unique(Befort6$Date2)[1:2]

dayNaRuns4 <- function(df) {
  # count number of NAs following each value until not NA
  # able to vertorize 'for' loop with lapply?
  N <- length(df$y2)
  runNA <- rep(0, N)
  for(i in 1:(N - 1)) {
    runNA[i] <- min(which(!is.na(df$y2[i + 1:N]))) - 1
  }
  runNA
}

dayGroup <- function(df) {
  Ny <- length(df$y2)
  group <- rep(NA, Ny)
  counter <- 1
  for(i in 1:Ny) {
    if(i == 1) {
      if(df$include[i]) df$group[i] <- counter # gets value 1, otherwise says NA
    } else {
      if(df$include[i]) {
        if(df$include[i - 1]) {
          group[i] <- counter # assign to previous group
        } else {
          counter <- counter + 1
          group[i] <- counter # assign to new group
        }
      }
    }
  }
  group
}


# http://www.r-statistics.com/wp-content/uploads/2010/04/Quantile.loess_.r
# The code was published on: http://www.r-statistics.com/2010/04/quantile-lowess-combining-a-moving-quantile-window-with-lowess-r-function
# Based on the algorithm published here: http://www.e-publications.org/ims/submission/index.php/AOAS/user/submissionFile/4295?confirm=37ca4b72
# http://en.wikipedia.org/wiki/Moving_average



Quantile.loess <- function(Y, X = NULL, 
                           number.of.splits = NULL,
                           window.size = 20,
                           percent.of.overlap.between.two.windows = NULL,
                           the.distance.between.each.window = NULL,
                           the.quant = 0.50,
                           window.alignment = c("center"), 
                           window.function = function(x) {quantile(x, the.quant, na.rm = TRUE)},
                           ...) {
  if(!is.null(number.of.splits)) {window.size <- ceiling(length(Y)/number.of.splits)}
  
  # If the.distance.between.each.window is not specified, let's make the distances fully distinct
  if(is.null(the.distance.between.each.window)) {the.distance.between.each.window <- window.size}
  
  # If percent.of.overlap.between.windows is not null, it will override the.distance.between.each.window 
  if(!is.null(percent.of.overlap.between.two.windows)) {
    the.distance.between.each.window <- window.size * (1 - percent.of.overlap.between.two.windows)
  }
  
  if(!require(zoo)) {
    print("zoo is not installed - please install it.")
    install.packages("zoo")
  }
  
  if(is.null(X)) {X <- index(Y)} # if we don't have any X, then Y must be ordered, in which case, we can use the indexes of Y as X.
  
  zoo.Y <- zoo(x = Y, order.by = X)  
  new.Y <- rollapply(zoo.Y, width = window.size, 
                     FUN = window.function,
                     by = the.distance.between.each.window,
                     align = window.alignment)
  new.X <- attributes(new.Y)$index
  new.Y.loess <- loess(new.Y ~ new.X, family = "sym", ...)$fitted 
  return(list(y = new.Y, x = new.X, y.loess = new.Y.loess))
}


plotDay <- function(df, useSpan, runLimit, plotTitle) {

  df$include <- with(df, ifelse(runNA > runLimit, FALSE, TRUE))
  df$group <- dayGroup(df)
  
  print(table(df$group, useNA = "ifany"))
  
  plotTitle <- paste(plotTitle, "Span =", useSpan, "NA run limit = ", runLimit)
  fileTitle <- gsub(" ", "", plotTitle)
    
  if(all(is.na(df$y2))) {
    cat(plotTitle, "\n")
    cat("Plot is not available due to all values missing.\n")
  } else {
    
    if(unique(df$crop) == "Wheat") proMax = 60
    else proMax = 120 # for Corn but not others?
    
    plotData <- subset(df, include == TRUE & !is.na(y2) & !is.na(DateTime.x))
    
    p <- ggplot(plotData, aes(x = DateTime.x, y = y2, color = field)) +
      scale_x_datetime() +
      labs(title = plotTitle, x = "Date and Time", y = "Productivity (t/h)") +
      theme_bw() +
      geom_point(size = 1, alpha = I(1)) +
      guides(colour = guide_legend(override.aes = list(size = 10))) +
      scale_y_continuous(expand = c(0, 0), limits = c(0, proMax))
    
    for(i in seq_along(unique(plotData$group))) {
      groupData <- subset(plotData, group == i)
      cat("Group =", i, "len(y2) =", length(groupData$y2), "missing =", sum(is.na(groupData$y2)))
      valid <- sum(!is.na(groupData$y2))
      cat(" valid =", valid, 
          "minX = ", min(groupData$DateTime.x), "maxX =", max(groupData$DateTime.x),
          "minY = ", min(groupData$y2        ), "maxY =", max(groupData$y2        ))
      if(valid > 3*runLimit) {
        groupSpan <- useSpan
      } else {
        groupSpan <- 1
      }
      cat(" groupSpan =", groupSpan, "\n")
      p <- p + stat_smooth(data = groupData, method = "loess", span = groupSpan, fullrange = FALSE, 
                           se = FALSE, na.rm = TRUE, color = 'black', size = I(2/3))
      QL <- Quantile.loess(Y = plotData$y2, X = plotData$DateTime.x, 
                           the.quant = 0.50,
                           window.size = 5,
                           window.alignment = c("center"))
      p <- p + geom_line(aes(x, y.loess, colour = "grey"), QL)
    }
    print(p)
    ggsave(paste0(fileTitle, ".png"))
  }
}

#plotDay(mergeDF, 0.25, 600, "Befort # 6 on 2014-07-03")
#plotDay(mergeDF, 0.25, 6000, "Befort # 6 on 2014-07-03")
#plotDay(mergeDF, 0.20, 600, "Befort # 6 on 2014-07-03")
#plotDay(mergeDF, 0.20, 3000, "Befort # 6 on 2014-07-03")

plotCropDate <- function(combine, plotTitle) {
  
  crops <- sort(unique(combine$crop))
  
  for(i in seq_along(crops)) {
    cat("i =", i, "Crop =", crops[i])
    cropData <- subset(combine, crop == crops[i])
    cat(" dim =", dim(cropData), "\n")
    
    dates <- sort(unique(cropData$Date2))
    
    for(j in seq_along(dates)) {
      cat(" j =", j, "Date =", dates[j])
      
      dateData <- subset(cropData, Date2 ==  dates[j])
      cat(" dim =", dim(dateData), "\n")
      
      x <- seq(as.numeric(dateData$DateTime[1]), 
               as.numeric(dateData$DateTime[length(dateData$DateTime)]), by = 1)

      df <- data.frame(DateTime = as.POSIXct(x, origin = "1970-01-01"))
      df$DateTime2 <- as.numeric(df$DateTime)
      dateData$DateTime2 <- as.numeric(dateData$DateTime)
      mergeDF <- merge(df, dateData, by = "DateTime2", all = TRUE)
      
      mergeDF$y1 <- with(mergeDF, ifelse(is.na(pro) | pro == 0, NA, pro))
      mergeDF$y2 <- with(mergeDF, ifelse(ms %in% c(4, 5), y1, NA)) # make non ms = 4/5 pro values NA
      
      mergeDF$runNA <- dayNaRuns4(mergeDF)
      
      plotDay(mergeDF, 0.25, 600, paste(plotTitle, crops[i], dates[j]))
    }
  }
}

plotCropDate(subset(Befort6, Date2 == "2014-08-28"), "Befort6")

sort(unique(Befort6$Date2))
[1] "2014-06-28" "2014-06-30" "2014-07-01" "2014-07-02" "2014-07-03" "2014-07-04" "2014-07-05" "2014-07-06" "2014-07-07" "2014-07-09"
[11] "2014-07-10" "2014-07-15" "2014-07-16" "2014-07-17" "2014-07-18" "2014-07-19" "2014-07-21" "2014-07-22" "2014-07-23" "2014-07-24"
[21] "2014-07-25" "2014-07-26" "2014-07-28" "2014-07-29" "2014-07-30" "2014-07-31" "2014-08-01" "2014-08-02" "2014-08-04" "2014-08-05"
[31] "2014-08-06" "2014-08-07" "2014-08-08" "2014-08-09" "2014-08-10" "2014-08-11" "2014-08-12" "2014-08-13" "2014-08-14" "2014-08-15"
[41] "2014-08-16" "2014-08-18" "2014-08-19" "2014-08-20" "2014-08-26" "2014-08-27" "2014-08-28" "2014-08-29" "2014-09-20" "2014-12-02"
[51] "2014-12-03" "2014-12-04" "2014-12-09" "2014-12-10" "2014-12-11" "2014-12-12" "2014-12-13" "2014-12-14" "2014-12-15" "2014-12-17"
[61] "2014-12-28" "2014-12-30" "2015-01-02" "2015-01-15" "2015-01-16" "2015-01-19" "2015-01-20" "2015-01-21" "2015-01-22" "2015-01-23"

#testData <- subset(Befort6, Date2 == "2014-08-28")
testData <- subset(Befort6, Date2 == "2015-01-23" & pro != 0)
with(testData, plot(DateTime, pro, pch = 20, col = "grey", cex = 0.5))
pro.lo <- loess(pro ~ as.numeric(DateTime), testData, span = 0.25)
testData$lo <- predict(pro.lo, data.frame(DateTime = as.numeric(testData$DateTime)), se = FALSE)
with(testData, lines(DateTime, lo, lwd = 4, col = "black"))

QL <- with(testData, Quantile.loess(Y = pro, X = as.numeric(DateTime), 
                     the.quant = 0.50,
                     window.size = 5,
                     window.alignment = c("center")))
points(QL$y.loess ~ QL$x, type = "l", col = "red", lwd = 4)