# smoothProtoV1.8.1.R
# Robert A. Stevens
# 12/16/15
# Purpose: Prototype times series plots with loess for Tableau implementation
#          using Befort &/or Premier fleets

# Revisions:
# 1. Created time series plots adjusted for time zone
# 2. Added adjustable lowes span value (e.g. 0.25)
# 3. Determined whether to predict all points (if no gaps) vs. a range of points (if gaps)
# 4. Updated new HDFS table names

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
library(quantreg) # for "lprq" - locally polynomial quantile regression
library(splines) # "bs" B-spline function

conn <- odbcConnect("HWX")

# To indentify variable names
#availData <- sqlQuery(conn, "describe dhvha01.wds_full_processed_output", believeNRows = FALSE)
availData <- sqlQuery(conn, "describe dhvha01.session_epoch_log", believeNRows = FALSE)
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
                    FROM   dhvha01.session_epoch_log
                    WHERE  serialnumber IN ('1H0S670SJD0765148', '1H0S670SCD0765161', '1H0S670SPD0765146',
                                            '1H0S670SVE0765266', '1H0S670SCE0765601')", 
                   believeNRows = FALSE)

#fileData <- allData # select whenever need to restart with original data (so don't have to re-read it from db)
dim(Befort) # 4,969,914 records & 124 variables on 5/19/15 & 5/22/15
            # 10000 & 124 in Lake2 on 8/20/15!  
            # 4,969,914 on 9/1/15 (and before) & 12/16/15


names(Befort) # corrected variable name problem,so don't need the next 3 lines anymore
#DFnames <- names(Befort)
#DFnames <- gsub("wds_full_processed_output.", "", DFnames)
#names(Befort) <- DFnames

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
Befort$Date2 <- as.character(Befort$Date,  tz = "America/Chicago")
Befort$field <- as.character(Befort$field) # change from factor to character

Befort6 <- subset(Befort, serialnumber == "1H0S670SPD0765146")

lprq3 <- function (x, y, h, tau = 0.5, m = 50) {
  xx <- seq(min(x), max(x), length = m)
  fv <- xx
  dv <- xx
  for (i in 1:length(xx)) {
    z <- x - xx[i]
    wx <- dnorm(z/h)
    r <- rq(y ~ z + I(z^2) + + I(z^3), weights = wx, tau = tau, ci = FALSE)
    fv[i] <- r$coef[1]
    dv[i] <- r$coef[2]
  }
  list(xx = xx, fv = fv, dv = dv)
}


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

plotDay <- function(plotData, useSpan, plotTitle) {
  
  plotData <- subset(plotData, !is.na(pro2))
  useH <- round(useSpan*length(plotData$pro2)/4)
  
  fileName <- gsub(" ", "", plotTitle)
  plotTitle <- paste0(plotTitle, "\nBlack = loess (", useSpan, "), Red = lprq (", useH, "), Blue = rq + bs (15), Green = Quantile.loess (5)")

  cat("  dim(plotData) =", dim(plotData), "\n")
  
  if(all(is.na(plotData$pro2))) {
    cat(plotTitle, "\n")
    cat("Plot is not available due to all values missing.\n")
  } else {
    
    if(unique(plotData$crop) == "Wheat") proMax = 60
    else proMax = 120 # for Corn but not others?
    
    tiff(filename = paste0(fileName, ".tiff"), width = 10, height = 7.5, units = 'in', res = 300)
    par(cex.main = 0.75)
    plot(pro2 ~ DateTime, data = plotData, pch = 20, col = "grey", cex = 0.5, ylim = c(0, proMax),
         xlab = "Time (tz = America/Chicago)",
         ylab = "Productivity (t/h)",
         main = plotTitle)
    
    plotData$x <- 1:length(plotData$DateTime)
    
    pro.lo <- loess(pro2 ~ x, plotData, span = useSpan)
    plotData$lo <- predict(pro.lo, data.frame(x = plotData$x), se = FALSE)
    lines(lo ~ DateTime, data = plotData, lwd = 2, col = "black")
    
    fit <- with(plotData, lprq3(x, pro2, h = useH, tau = 0.5))
    fit <- data.frame(x = round(fit$xx), fv = fit$fv)
    plotData <- merge(plotData, fit, by = "x", all.y = TRUE)
    lines(plotData$DateTime, plotData$fv, col = "red", lwd = 2)
    
    X <- model.matrix(pro2 ~ bs(x, df = 15), data = plotData)
    fit2a <- rq(pro2 ~ bs(x, df = 15), tau = 0.5, data = plotData)
    fit2b <- X%*%fit2a$coef
    lines(plotData$DateTime, fit2b, col = "blue", lwd = 2)
    
    QL <- with(plotData, Quantile.loess(Y = pro2, X = x, 
                                        the.quant = 0.50,
                                        window.size = 5,
                                        window.alignment = c("center")))
    QL <- data.frame(x = round(QL$x), y.loess = QL$y.loess)
    plotData <- merge(plotData, QL, by = "x", all.y = TRUE)
    #lines(QL$x, QL$y.loess, col = "green", lwd = 2)
    lines(plotData$DateTime, plotData$y.loess, col = "green", lwd = 2)
    
    dev.off()
  }
}

plotCropDate <- function(combine, useSpan, plotTitle) {
  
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
      
      dateData$pro1 <- with(dateData, ifelse(is.na(pro) | pro == 0, NA, pro))
      dateData$pro2 <- with(dateData, ifelse(ms %in% c(4, 5), pro1, NA)) # make non ms = 4 or 5 pro values NA
      
      plotDay(dateData, useSpan, paste(plotTitle, crops[i], dates[j]))
    }
  }
}


testData <- subset(Befort6, Date2 == "2014-07-03")
plotCropDate(testData, 0.20, "Befort6")

plotCropDate(Befort6, 0.20, "Befort6")
