# valueAdjV3.5.R
# Robert A. Stevens, 01/13/17
# Common R commands and functions for Yield Adjustment scripts

options(warn=-1)
# load libraries/packages
suppressPackageStartupMessages(library(ggplot2))    # Called by ggmap
suppressPackageStartupMessages(library(ggmap))      # Used for Google Earth style plots
suppressPackageStartupMessages(library(colorRamps)) # for matlab.like(...)
suppressPackageStartupMessages(library(mgcv))       # for 'gam' - no "lo"?
suppressPackageStartupMessages(library(grid))       # needed to implement "theme(plot.margin=unit(c(0,0,0,0),"mm"))"?
suppressPackageStartupMessages(library(gridExtra))  # for 'grid.arrange'
suppressPackageStartupMessages(library(doBy))       # for summaryBy
suppressPackageStartupMessages(library(mapproj))    # necessary?
suppressPackageStartupMessages(library(sqldf))      # 
suppressPackageStartupMessages(library(plyr))       # for 'arrange'
suppressPackageStartupMessages(library(RJSONIO))    # fix issue with ggmap and proxy server with RMarkdown
suppressPackageStartupMessages(library(RCurl))      # fix issue with ggmap and proxy server with RMarkdown
suppressPackageStartupMessages(library(scales))     # for 'pretty_breaks'
suppressPackageStartupMessages(library(doBy))       # for 'summaryBy'
suppressPackageStartupMessages(library(fields))     # for 'drape.plot' and 'tim.color'
suppressPackageStartupMessages(library(akima))      # for 'interp'
suppressPackageStartupMessages(library(Imap))       # for 'gdist'
suppressPackageStartupMessages(library(tgp))        # for 'interp.loess'

Sys.setenv("http_proxy" = "http://proxyapp.dx.deere.com:80/")

# apply to each combine and select the max yul?

findYUL3 <- function(yield) {
  minYield <- 0
  maxYield <- 50
  cutOff   <- 1e-3
  
  df <- data.frame(yield = yield)
  d <- with(subset(df, yield < maxYield), density(yield, adjust = 5))
  d0 <- data.frame(x = d$x, y = d$y)
  d1 <- subset(d0, x > minYield & x < maxYield)
  d2 <- subset(d1, y > cutOff)
  yul <- ceiling(max(d2$x))
  f <- ecdf(HA2$yield) 
  p <- f(yul)
  cat("Using Yield Upper Limit =", yul, ", which is the", round(100*p, 3), "percentile of the yield distribution.\n")
  yul
}

calcYield2 <- function(data) {
  # calculate new mass flow value and productivity values
  mfucf <- 10      # mass_flow_unit_correction_factor (convert from kg/m^2 to t/ha)  
  pul   <- 150     # pro upper limit (upper saturation of productvity in [t/h])
  m2p   <- 3.6     # mass flow to productivity conversion factor
  mul   <- pul/m2p # ~41.7, mass flow upper limit corresponding to pro upper limit = 150 and pro = 3.6*mf
  
  data$mf <- with(data, ifelse(mf > mul, mul, mf)) # truncate mf at upper limit for yield and pro calcs
  data$mf <- with(data, ifelse(mf > 0, mf, NA)) # added in case mf == 0 in MS 4 or 5 (when include all data)
  
  data$hwu <- with(data, ifelse(hwu > hwi, hwi, hwu)) # correction for corn
  
  data$denominator <- with(data, hwu*gpssp)
  data$yield <- with(data, ifelse(denominator > 0, mfucf*m2p*mf/denominator, NA))

  data$pro <- m2p*data$mf
  data
}

getMap <- function(df) {
  
  mapLon <- with(df, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
  mapLat <- with(df, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)
  
  cat('The location is:\n')
  print(revgeocode(c(mapLon, mapLat))) # causes conflict in Linux cluster version (not PC version)
  
  map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 12, maptype = "satellite", color = "bw")
  
  p1 <- suppressMessages(ggmap(map) + 
                           scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
                           scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)))
  print(p1)
  map
}

getMap2 <- function(df) {
  
  mapLon <- with(df, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
  mapLat <- with(df, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)
  
  #cat('The location is:\n')
  #print(revgeocode(c(mapLon, mapLat))) # causes conflict in Linux cluster version (not PC version)
  
  map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 12, maptype = "satellite", color = "bw")
  
  #p1 <- suppressMessages(ggmap(map) + 
  #                         scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
  #                         scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)))
  #print(p1)
  map
}

plotDates <- function(df) {
  if(nDates > 1) {
    df$Date <- as.factor(df$Date)
    plotTitle <- "Location by Dates"
    p1 <- suppressMessages(
      ggmap(map) + 
        geom_point(data = df, aes(x = lon, y = lat, color = Date), size = I(1), alpha = I(1)) +
        labs(title = plotTitle, x = "", y = "") +
        guides(colour = guide_legend(override.aes = list(size = 10))) +
        theme(axis.ticks = element_blank(), axis.text = element_blank()) +
        scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
        scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) +
        coord_map()
    )
    print(p1)
    print(p1 + facet_grid(Combine ~ Date))
  }
}

checkYcf <- function(df) {
  ycfChanges <- FALSE
  
  if(nCalibrate > 1) {
    cat("Number of Yield Calibration Factor (ycf) values =", nCalibrate, 
        ", so check if it changes within combine.\n")
    cat("Yield Calibration Factor (ycf) values and epoch counts by Combine\n")
    ycfCombine <- with(df, table(Combine, ycf))
    print(ycfCombine)
    if(nCombines == 1) {
      if(length(unique(ycfCombine)) > 1) {
        ycfChanges <- TRUE
      }
    } else if(length(unique(ycfCombine)) > (nCombines + 1)) {
      ycfChanges <- TRUE
    } 
  }
  
  if(ycfChanges) {
    cat("ycf changes within combine.\n")
    plotTitle <- "YCF by Location"
    p1 <- suppressMessages(
      ggplot(data = df, aes(x = lon, y = lat, color = ycf)) + 
        geom_point(size = I(1)) +
        labs(title = plotTitle, x = "", y = "") +
        scale_colour_gradientn(colours = matlab.like(64), 
                               guide = guide_colorbar(barwidth = 1, barheight = 25)) +
        theme(axis.ticks = element_blank(), axis.text = element_blank()) +
        #scale_x_continuous(breaks = NULL) +
        #scale_y_continuous(breaks = NULL) +
        scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0), breaks = NULL) +
        scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0), breaks = NULL) +
        coord_map()
    )
    print(p1)
    
    if(nCombines > 1) {
      p2 <- p1 + facet_wrap(~ Combine, ncol = 2)
      print(p2)
    } 
  } else cat("Each combine's ycf is constant.\n")
  ycfChanges
}

# adjYield1 <- function(y0, m0, m1) {
#   y1 <- y0*m1/m0
# }

adjValue <- function(y0, m0, m1) {
  y1 <- y0*m1/m0
}

# GAM approach
# smoothValues <- function(df, YIELD, CM, ALT, ASLLH, ASLRH, CSL, CSP) {
#   
#   if(nCombines == 1) { # only one combine
#     
#     # adjust altitude
#     fit <- gam(a1 ~ s(lon, lat, k = nbs), data = df) # no transformation
#     #print(summary(fit))
#     df$a2 <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
#     df$a2[is.infinite(df$a2)] <- NA # eliminate any 'inf' values
#     M1    <- mean(df$a2, na.rm = TRUE)
#     df$a2 <- adjValue(df$a2, M1, ALT)
#     
#   } else { # more than one combine and YCF combination
#     
#     cat("gam will use the '(Intercept)' term (the first Combine", Combines[1], ") to smooth yield\n")
#     df$CombineF <- as.factor(df$Combine) # use Combine as a factor in the GAM
#     
#     # adjust altitude
#     fit <- gam(a1 ~ CombineF + s(lon, lat, k = nbs), data = df) # using logistic transformation
#     #print(summary(fit))
#     df$a2 <- predict(fit, data.frame(CombineF = df$CombineF[1], lon = df$lon, lat = df$lat), se.fit = FALSE)
#     df$a2[is.infinite(df$a2)] <- NA # eliminate any 'inf' values
#     for(i in seq_along(Combines)) {
#       M1 <- with(subset(df, Combine == Combines[i]), mean(a2, na.rm = TRUE)) 
#       df$a2 <- with(df, ifelse(Combine == Combines[i], adjValue(a2, M1, ALT), a2))
#     }
#     
#   }
#   df
# }

smoothYield <- function(x, Factor, lon, lat, MeanVal, Kval) {
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  #print(Factors) # for debugging - delete later
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(log(x + 1) ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(log(x + 1) ~ s(lon, lat, k  = Kval), data = df)}
    
    print(summary(fit))
    df$y  <- exp(predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)) - 1
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    cat("gam will use the '(Intercept)' term (the first machine", Factors[1], ") to smooth values.\n")
    df$Factor <- as.factor(df$Factor) # make sure a 'factor' is used in GAM
    
    if(Kval == 0) {fit <- gam(log(x + 1) ~ Factor + s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(log(x + 1) ~ Factor + s(lon, lat, k  = Kval), data = df)} 
    print(summary(fit))
    df$y <- exp(predict(fit, data.frame(Factor = df$Factor[1], lon = df$lon, lat = df$lat), se.fit = FALSE)) - 1
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    for(i in seq_along(Factors)) {
      M1 <- with(subset(df, Factor == Factors[i]), mean(y, na.rm = TRUE)) 
      df$y  <- with(df, ifelse(Factor == Factors[i], adjValue(y, M1, MeanVal), y))
    }
    
  }
  df$y
}

smoothMoist <- function(x, Factor, lon, lat, MeanVal, Kval) {
  
  x <- cmLogistic(x)
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y  <- with(df, 100*exp(y)/(1 + exp(y)))
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    cat("gam will use the '(Intercept)' term (the first Machine", Factors[1], ") to smooth values.\n")
    df$Factor <- as.factor(df$Factor) # make sure a 'factor' is used in GAM
    
    if(Kval == 0) {fit <- gam(x ~ Factor + s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ Factor + s(lon, lat, k  = Kval), data = df)} 
    print(summary(fit))
    df$y <- predict(fit, data.frame(Factor = df$Factor[1], lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y <- with(df, 100*exp(y)/(1 + exp(y)))
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    for(i in seq_along(Factors)) {
      M1 <- with(subset(df, Factor == Factors[i]), mean(y, na.rm = TRUE)) 
      df$y  <- with(df, ifelse(Factor == Factors[i], adjValue(y, M1, MeanVal), y))
    }
    
  }
  df$y
}

smoothScore <- function(x, Factor, lon, lat, MeanVal, Kval) {
  # no shifting mean after smoothing
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    df$y  <- with(df, ifelse(y <   0,   0, y)) # remove any negative values before adjustment
    df$y  <- with(df, ifelse(y > 100, 100, y)) # remove any values greater than 100 before adjustment
    #M1 <- mean(df$y, na.rm = TRUE)
    #df$y  <- adjValue(df$y, M1, MeanVal)
    #df$y  <- with(df, ifelse(y <   0,   0, y)) # remove any negative values after adjustment (should never happen)
    #df$y  <- with(df, ifelse(y > 100, 100, y)) # remove any values greater than 100 after adjustment
    
  } else { # more than one Factor
    
    #cat("gam will use the '(Intercept)' term (the first Machine", Factors[1], ") to smooth values.\n")
    df$Factor <- as.factor(df$Factor) # make sure a 'factor' is used in GAM
    
    if(Kval == 0) {fit <- gam(x ~ Factor + s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ Factor + s(lon, lat, k  = Kval), data = df)} 
    print(summary(fit))
    #df$y <- predict(fit, data.frame(Factor = df$Factor[1], lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y <- predict(fit, data.frame(Factor = df$Factor, lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    df$y  <- with(df, ifelse(y <   0,   0, y)) # remove any negative values before adjustment
    df$y  <- with(df, ifelse(y > 100, 100, y)) # remove any values greater than 100 before adjustment
    #for(i in seq_along(Factors)) {
    #  M1 <- with(subset(df, Factor == Factors[i]), mean(y, na.rm = TRUE)) 
    #  df$y  <- with(df, ifelse(Factor == Factors[i], adjValue(y, M1, MeanVal), y))
    #}
    #df$y  <- with(df, ifelse(y <   0,   0, y)) # remove any negative values after adjustment (should never happen)
    #df$y  <- with(df, ifelse(y > 100, 100, y)) # remove any values greater than 100 after adjustment
  }
  df$y
}

smoothValue <- function(x, Factor, lon, lat, MeanVal, Kval) {
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    cat("gam will use the '(Intercept)' term (the first Machine", Factors[1], ") to smooth values.\n")
    df$Factor <- as.factor(df$Factor) # make sure a 'factor' is used in GAM
    
    if(Kval == 0) {fit <- gam(x ~ Factor + s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ Factor + s(lon, lat, k  = Kval), data = df)} 
    print(summary(fit))
    df$y <- predict(fit, data.frame(Factor = df$Factor[1], lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    for(i in seq_along(Factors)) {
      M1 <- with(subset(df, Factor == Factors[i]), mean(y, na.rm = TRUE)) 
      df$y  <- with(df, ifelse(Factor == Factors[i], adjValue(y, M1, MeanVal), y))
    }
    
  }
  df$y
}

smoothValue2 <- function(x, Factor, lon, lat, MeanVal, Kval) {
  # shift mean after smoothing by combine
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    for(i in seq_along(Factors)) {
      cat("\nFor combine", Factors[i], "\n")
      subsetDF <- subset(df, Factor == Factors[i])
      
      if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = subsetDF)}
      else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = subsetDF)} 
      print(summary(fit))
      
      subsetDF$y <- predict(fit, data.frame(lon = subsetDF$lon, lat = subsetDF$lat), se.fit = FALSE)
      subsetDF$y[is.infinite(subsetDF$y)] <- NA # eliminate any 'inf' values
      
      M0 <- mean(subsetDF$x, na.rm = TRUE) # original mean
      M1 <- mean(subsetDF$y, na.rm = TRUE) # new mean
      subsetDF$y  <- with(subsetDF, adjValue(y, M1, M0))
      df$y[df$Factor == Factors[i]] <- subsetDF$y
    }
  }
  df$y
}

smoothPercent <- function(x, Factor, lon, lat, MeanVal, Kval) {
  
  x <- logistic(x)
  
  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y  <- with(df, 100*exp(y)/(1 + exp(y)))
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    cat("gam will use the '(Intercept)' term (the first Machine", Factors[1], ") to smooth values.\n")
    df$Factor <- as.factor(df$Factor) # make sure a 'factor' is used in GAM
    
    if(Kval == 0) {fit <- gam(x ~ Factor + s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ Factor + s(lon, lat, k  = Kval), data = df)} 
    print(summary(fit))
    df$y <- predict(fit, data.frame(Factor = df$Factor[1], lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y <- with(df, 100*exp(y)/(1 + exp(y)))
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    for(i in seq_along(Factors)) {
      M1 <- with(subset(df, Factor == Factors[i]), mean(y, na.rm = TRUE)) 
      df$y  <- with(df, ifelse(Factor == Factors[i], adjValue(y, M1, MeanVal), y))
    }
    
  }
  df$y
}

smoothPercent2 <- function(x, Factor, lon, lat, MeanVal, Kval) {
  # shift mean after smoothing by combine
  
  x0 <- x
  x <- logistic(x)
  df <- data.frame(x, Factor, lon, lat, x0)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = df)}
    else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = df)}
    print(summary(fit))
    df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
    df$y  <- with(df, 100*exp(y)/(1 + exp(y)))
    df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
    M1 <- mean(df$y, na.rm = TRUE)
    df$y  <- adjValue(df$y, M1, MeanVal)
    
  } else { # more than one Factor
    
    for(i in seq_along(Factors)) {
      cat("\nFor combine", Factors[i], "\n")
      subsetDF <- subset(df, Factor == Factors[i])
      
      if(Kval == 0) {fit <- gam(x ~ s(lon, lat, bs = "ad"), data = subsetDF)}
      else          {fit <- gam(x ~ s(lon, lat, k  = Kval), data = subsetDF)} 
      print(summary(fit))
      
      subsetDF$y <- predict(fit, data.frame(lon = subsetDF$lon, lat = subsetDF$lat), se.fit = FALSE)
      subsetDF$y <- with(subsetDF, 100*exp(y)/(1 + exp(y)))
      subsetDF$y[is.infinite(subsetDF$y)] <- NA # eliminate any 'inf' values
      
      M0 <- mean(subsetDF$x0, na.rm = TRUE) # original mean
      M1 <- mean(subsetDF$y, na.rm = TRUE) # new mean
      subsetDF$y  <- with(subsetDF, adjValue(y, M1, M0))
      df$y[df$Factor == Factors[i]] <- subsetDF$y
    }
  }
  df$y
}

smoothCount <- function(x, Factor, lon, lat, MeanVal, Kval) {
  # shift mean after smoothing by combine

  df <- data.frame(x, Factor, lon, lat)
  
  Factors <- sort(unique(as.character(df$Factor))) # levels of Factor (e.g. combines)
  nFactors <- length(Factors)
  
  if(nFactors == 1) { # only one Factor
    
    if(sum(df$x, na.rm = TRUE) > 0) { # make sure there are some count values!
      if(Kval == 0) {fit <- gam(sqrt(x) ~ s(lon, lat, bs = "ad"), data = df)}
      else          {fit <- gam(sqrt(x) ~ s(lon, lat, k  = Kval), data = df)}
      print(summary(fit))
      df$y  <- predict(fit, data.frame(lon = df$lon, lat = df$lat), se.fit = FALSE)
      df$y[is.infinite(df$y)] <- NA # eliminate any 'inf' values
      df$y  <- with(df, ifelse(y < 0, 0, y)) # remove any negative values before adjustment
      df$y  <- df$y^2
      M1 <- mean(df$y, na.rm = TRUE)
      df$y  <- adjValue(df$y, M1, MeanVal)
    } else {
      df$y <- 0
    }
    
  } else { # more than one Factor
    
    for(i in seq_along(Factors)) {
      cat("\nFor combine", Factors[i], "\n")
      subsetDF <- subset(df, Factor == Factors[i])
      
      if(sum(df$x, na.rm = TRUE) > 0) { # make sure there are some count values!
        if(Kval == 0) {fit <- gam(sqrt(x) ~ s(lon, lat, bs = "ad"), data = subsetDF)}
        else          {fit <- gam(sqrt(x) ~ s(lon, lat, k  = Kval), data = subsetDF)} 
        print(summary(fit))
      
        subsetDF$y <- predict(fit, data.frame(lon = subsetDF$lon, lat = subsetDF$lat), se.fit = FALSE)
      
        subsetDF$y[is.infinite(subsetDF$y)] <- NA # eliminate any 'inf' values
        subsetDF$y <- with(subsetDF, ifelse(y < 0, 0, y)) # remove any negative values before adjustment
        subsetDF$y <- subsetDF$y^2 # transform back to original scale
        M0 <- mean(subsetDF$x, na.rm = TRUE) # original mean
        M1 <- mean(subsetDF$y, na.rm = TRUE) # new mean
        subsetDF$y  <- with(subsetDF, adjValue(y, M1, M0))
      } else {
        subsetDF$y <- 0
      }
      df$y[df$Factor == Factors[i]] <- subsetDF$y
    }
  }
  df$y
}

plotYCF <- function(df, ycfChanges) {
  # plot density by combine and ycf before and after scaling
  
  df$YCF <- as.factor(df$ycf) 
  
  p1 <- ggplot(data = df, aes(x = yield, color = YCF)) + 
    geom_density(size = 1) +
    labs(title = "", x = "Original Yield (t/ha)") +
    scale_x_continuous(limits = c(0, yul)) +
    theme(legend.text  = element_text(size = 10), 
          legend.title = element_text(size = 10), 
          plot.title   = element_text(size = 20),
          axis.title.x = element_text(size = 15), 
          axis.text.x  = element_text(size = 15),
          axis.title.y = element_text(size = 10),
          axis.text.y  = element_text(size = 10)) +
    facet_wrap(~ Combine)
  print(p1)
  
  if(ycfChanges) {
    p2 <- ggplot(data = df, aes(x = yield1, color = YCF)) + 
      geom_density(size = 1) +
      labs(title = "", x = "Scaled Yield (t/ha)") +
      scale_x_continuous(limits = c(0, yul)) +
      theme(legend.text  = element_text(size = 10), 
            legend.title = element_text(size = 10), 
            plot.title   = element_text(size = 20),
            axis.title.x = element_text(size = 15), 
            axis.text.x  = element_text(size = 15),
            axis.title.y = element_text(size = 10),
            axis.text.y  = element_text(size = 10)) +
      facet_wrap(~ Combine)
    print(p2)
  } 
}

calcMF3 <- function(data, yul) {
  # calculate new mass flow, yield, and productivity values
  mfucf <- 10      # mass_flow_unit_correction_factor (convert from kg/m^2 to t/ha)
  pul   <- 150     # pro upper limit (upper saturation of productvity in [t/h])
  m2p   <- 3.6     # mass flow to productivity conversion factor
  mul   <- pul/m2p # ~41.7, mass flow upper limit corresponding to pro upper limit = 150 and pro = 3.6*mf

  data$hwu <- with(data, ifelse(hwu > hwi, hwi, hwu)) # correction for corn
  
  data$yield2 <- with(data, ifelse(yield2 > yul, yul, yield2)) # already applied, but double-check
  data$mf1  <- with(data, hwu*gpssp*yield2/(mfucf*m2p))
  data$mf1  <- with(data, ifelse(mf1 > mul, mul, mf1))
  
  data$pro1 <- m2p*data$mf1
  data
}

cmLogistic <- function(x) {
  # calculate logistic transformation for cm (Crop Moisture)
  minCM <-   0 # minimum possible (NA for logistic trans)
  maxCM <- 100 # maximum possible (NA for logistic trans)
  
  x <- ifelse(x <= minCM, NA, x) 
  x <- ifelse(x >= maxCM, NA, x)
  
  x <- x/100 # # turn % (0 - 100) into a proportion (0 - 1)
  
  y <- log(x/(1 - x)) # then x <- 100*exp(y)/(1 + exp(y))
  y
}

logistic <- function(x) {
  # calculate logistic transformation for Percentages, e.g. cm (Crop Moisture) & tv (tailings)
  minX <-   0 # minimum possible (NA for logistic trans)
  maxX <- 100 # maximum possible (NA for logistic trans)
  
  x <- ifelse(x <= minX, NA, x) 
  x <- ifelse(x >= maxX, NA, x)
  
  x <- x/100 # # turn % (0 - 100) into a proportion (0 - 1)
  
  y <- log(x/(1 - x)) # then x <- 100*exp(y)/(1 + exp(y))
  y
}

yieldTable3 <- function(data) {
  Machine <- as.character(sort(unique(data$Combine)))
  Epochs  <- summaryBy(yield2 ~ Combine, data = data, FUN = length)[2]
  AvgYld0 <- summaryBy(yield ~ Combine, data = data, FUN = mean, na.rm = TRUE)[2]
  yld0    <- mean(data$yield, na.rm = TRUE)
  pDev0   <- round(100*(AvgYld0 - yld0)/AvgYld0, 1)
  span0   <- round(max(pDev0) - min(pDev0), 1)
  AvgYld1 <- summaryBy(yield2 ~ Combine, data = data, FUN = mean, na.rm = TRUE)[2]
  yld1    <- mean(data$yield2, na.rm = TRUE)
  pDev1   <- round(100*(AvgYld1 - yld1)/AvgYld1, 1)
  span1   <- round(max(pDev1) - min(pDev1), 1)
  AvgYld0 <- round(AvgYld0, 1)
  AvgYld1 <- round(AvgYld1, 1)
  yld0    <- round(yld0, 1)
  yld1    <- round(yld1, 1)
  output  <- data.frame(Epochs, AvgYld0, pDev0, AvgYld1, pDev1)
  names(output) <- c("Epochs", "AvgYield0", "PercentDev0", "AvgYield1", "PercentDev1")
  totals  <- c(sum(Epochs), yld0, span0, yld1, span1)
  names(totals) <- c("Epochs", "AvgYield0", "PercentDev0", "AvgYield1", "PercentDev1")
  output <- rbind(output, totals)
  row.names(output) <- c(Machine, "  Totals:")
  output
}

cmTable <- function(data) {
  Machine <- as.character(sort(unique(data$Combine)))
  Epochs  <- summaryBy(cm2 ~ Combine, data = data, FUN = length)[2]
  AvgCM0  <- summaryBy(cm ~ Combine, data = data, FUN = mean, na.rm = TRUE)[2]
  cm0     <- mean(data$cm, na.rm = TRUE)
  pDev0   <- round(100*(AvgCM0 - cm0)/AvgCM0, 1)
  span0   <- round(max(pDev0) - min(pDev0), 1)
  AvgCM1  <- summaryBy(cm2 ~ Combine, data = data, FUN = mean, na.rm = TRUE)[2]
  cm1     <- mean(data$cm2, na.rm = TRUE)
  pDev1   <- round(100*(AvgCM1 - cm1)/AvgCM1, 1)
  span1   <- round(max(pDev1) - min(pDev1), 1)
  AvgCM0  <- round(AvgCM0, 1)
  AvgCM1  <- round(AvgCM1, 1)
  cm0     <- round(cm0, 1)
  cm1     <- round(cm1, 1)
  output  <- data.frame(Epochs, AvgCM0, pDev0, AvgCM1, pDev1)
  names(output) <- c("Epochs", "AvgMoisture0", "PercentDev0", "AvgMoisture1", "PercentDev1")
  totals  <- c(sum(Epochs), cm0, span0, cm1, span1)
  names(totals) <- c("Epochs", "AvgMoisture0", "PercentDev0", "AvgMoisture1", "PercentDev1")
  output <- rbind(output, totals)
  row.names(output) <- c(Machine, "  Totals:")
  output
}

plotDensityC <- function(x, scaleName, source, Combine) {
  
  df <- data.frame(x = x, source = source, Combine = Combine)
  
  rng1 <- with(subset(df, source == "Adjusted"), quantile(x, c(1 - per_conf, per_conf), na.rm = TRUE))
  
  minX <- rng1[1]
  maxX <- rng1[2]
  
  df$x <- with(df, ifelse(x < minX, minX, x))
  df$x <- with(df, ifelse(x > maxX, maxX, x))
  
  p <- ggplot(data = df, aes(x, color = Combine)) + 
    geom_density(size = 1) +
    labs(x = scaleName) +
    theme(legend.text  = element_text(size = 10), 
          legend.title = element_text(size = 10), 
          plot.title   = element_text(size = 20),
          axis.title.x = element_text(size = 15), 
          axis.text.x  = element_text(size = 15),
          axis.title.y = element_text(size = 10),
          axis.text.y  = element_text(size = 10)) +
    facet_wrap(~ source, ncol = 1)
  print(p)
}


plotDenC3 <- function(x, scaleName, source, Combine) {
  
  df <- data.frame(x = x, source = source)
  
  rng1 <- with(subset(df, source == "Adjusted"), quantile(x, c(1 - per_conf, per_conf), na.rm = TRUE))
  
  minX <- rng1[1]
  maxX <- rng1[2]
  
  df$x <- with(df, ifelse(x < minX, minX, x))
  df$x <- with(df, ifelse(x > maxX, maxX, x))
  
  p <- ggplot(data = df, aes(x, color = Combine)) + 
    geom_density(size = 1) +
    labs(x = scaleName, y = NULL) +
    theme(legend.text  = element_text(size = 6), 
          legend.title = element_blank(), 
          plot.title   = element_text(size = 10),
          axis.title.x = element_text(size = 10), 
          axis.text.x  = element_text(size = 10),
          axis.text.y  = element_blank(),
          axis.ticks.y = element_blank(),
          legend.position = "top",
          plot.margin = unit(c(0, 0, 0, 0), "in")) +
    facet_wrap(~ source, ncol = 1)
  p
}

plotDenC4 <- function(x, scaleName, source, Combine) {
  
  df <- data.frame(x = x, source = source, Combine = Combine)
  df <- subset(df, source == " Original")
  
  p <- ggplot(data = df, aes(x, color = Combine)) + 
    geom_density(size = 1) +
    labs(x = scaleName, y = NULL) +
    theme(legend.text  = element_text(size = 6), 
          legend.title = element_blank(), 
          plot.title   = element_text(size = 10),
          axis.title.x = element_text(size = 10), 
          axis.text.x  = element_text(size = 10),
          axis.title.y = element_text(size = 8),
          axis.text.y  = element_text(size = 8),
          legend.position = "top") +
    facet_wrap(~ source, ncol = 1)
  p
}

plotHist <- function(x, scaleName, source, Combine) {
  
  df <- data.frame(x = x, source = source, Combine = Combine)
  df <- subset(df, source == " Original")
  
  p <- ggplot(data = df, aes(x, fill = Combine)) + 
    geom_bar() +
    labs(x = scaleName, y = NULL) +
    theme(legend.text  = element_text(size = 6), 
          legend.title = element_blank(), 
          plot.title   = element_text(size = 10),
          axis.title.x = element_text(size = 10), 
          axis.text.x  = element_text(size = 10),
          axis.title.y = element_text(size = 8),
          axis.text.y  = element_blank(),
          axis.ticks.y = element_blank(),
          legend.position = "top",
          plot.margin = unit(c(0, 0, 0, 0), "in")) +
    facet_wrap(~ source, ncol = 1) +
    scale_y_continuous(breaks = pretty_breaks())
  p
}

plotDensityC2 <- function(x, scaleName, source, Combine) {
  
  df <- data.frame(x = x, source = source, Combine = Combine)
  df <- subset(df, source == " Original")
  
  rng1 <- quantile(df$x, c(1 - per_conf, per_conf), na.rm = TRUE)
  
  minX <- rng1[1]
  maxX <- rng1[2]
  
  df$x <- with(df, ifelse(x < minX, minX, x))
  df$x <- with(df, ifelse(x > maxX, maxX, x))
  
  p <- ggplot(data = df, aes(x, color = Combine)) + 
    geom_density(size = 1) +
    labs(x = scaleName) +
    theme(legend.text  = element_text(size = 10), 
          legend.title = element_text(size = 10), 
          plot.title   = element_text(size = 20),
          axis.title.x = element_text(size = 15), 
          axis.text.x  = element_text(size = 15),
          axis.title.y = element_text(size = 10),
          axis.text.y  = element_text(size = 10)) +
    facet_wrap(~ source)
    #facet_wrap(~ source, ncol = 1)
  print(p)
}

plotMapC <- function(df, lon, lat, mapColor, scaleName) {
  xName <- substitute(lon)
  yName <- substitute(lat)
  zName <- substitute(mapColor)
  
  #rng0 <- with(subset(df, source == " Original"), quantile(zName, c(1- per_conf, per_conf), na.rm = TRUE))
  #rng1 <- with(subset(df, source == "Adjusted") , quantile(zName, c(1- per_conf, per_conf), na.rm = TRUE))
  
  rng0 <- quantile(df[df$source == " Original", "zName"], c(1 - per_conf, per_conf), na.rm = TRUE)
  rng1 <- quantile(df[df$source == "Adjusted" , "zName"], c(1 - per_conf, per_conf), na.rm = TRUE)

  minZ <- min(rng0[1], rng1[1])
  maxZ <- max(rng0[2], rng1[2])
  
  #df$zName <- with(df, ifelse(zName < minZ, minZ, zName))
  #df$zName <- with(df, ifelse(zName > maxZ, maxZ, zName))
  
  df[df$zName < minZ, "zName"] <- minZ
  df[df$zName > maxZ, "zName"] <- maxZ
  
  aes <- eval(substitute(aes(x, y, color = z), list(x = xName, y = yName, z = zName)))
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 8), 
                                    guide = guide_colorbar(barwidth = 1, barheight = 35),
                                    name = scaleName)
  
  p <- ggmap(map) +
    geom_point(data = df, aes, size = I(1), alpha = I(1)) +
    labs(x = "", y = "") +
    scaling +
    theme(axis.ticks = element_blank(), 
          axis.text = element_blank()) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  #print(p + facet_wrap(~ source, ncol = 1))
  print(p + facet_wrap(~ source, ncol = 2))
  
  if(nCombines > 1) {
    p <- p + facet_grid(source ~ Combine)
    print(p)
  }
}


plotMapC2 <- function(lon, lat, mapColor, scaleName, source, Combine) {
  
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source, Combine = Combine)

  # DP 01/03/17
  #	Need more consistency in the display scaling used on the different diagnostics plots and 
  #   would like to better understand the current method being used
  #	My initial thought is to set the upper and lower display scale from the percentiles of the 
  #   smoothed data and not the raw to get better visible use of the display range
  
  #rng0 <- with(subset(df, source == " Original"), quantile(mapColor, c(1- per_conf, per_conf), na.rm = TRUE))
  rng1 <- with(subset(df, source == "Adjusted"), quantile(mapColor, c(1 - per_conf, per_conf), na.rm = TRUE))
  
  #minZ <- min(rng0[1], rng1[1])
  #maxZ <- max(rng0[2], rng1[2])
  minZ <- rng1[1]
  maxZ <- rng1[2]
  
  df$mapColor <- with(df, ifelse(mapColor < minZ, minZ, mapColor))
  df$mapColor <- with(df, ifelse(mapColor > maxZ, maxZ, mapColor))
  
  #aes <- eval(substitute(aes(x, y, color = z), list(x = xName, y = yName, z = zName)))
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 8), 
                                    guide = guide_colorbar(barwidth = 1, barheight = 35),
                                    name = scaleName)
  
  p <- ggmap(map) +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1), alpha = I(1)) +
    labs(x = "", y = "") +
    scaling +
    theme(axis.ticks = element_blank(), 
          axis.text = element_blank()) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  #print(p + facet_wrap(~ source, ncol = 1))
  print(p + facet_wrap(~ source, ncol = 2))
  
  if(nCombines > 1) {
    p <- p + facet_grid(source ~ Combine)
    print(p)
  }
}


plotMapC4 <- function(lon, lat, mapColor, scaleName, source) {
  
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source)
  
  rng1 <- with(subset(df, source == "Adjusted"), quantile(mapColor, c(1 - per_conf, per_conf), na.rm = TRUE))
  
  minZ <- rng1[1]
  maxZ <- rng1[2]
  
  df$mapColor <- with(df, ifelse(mapColor < minZ, minZ, mapColor))
  df$mapColor <- with(df, ifelse(mapColor > maxZ, maxZ, mapColor))
  
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 5), 
                                    guide = guide_colorbar(barwidth = 10, barheight = 1),
                                    name = "")
  
  p <- ggmap(map, extent = "device") +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1), alpha = I(1)) +
    labs(x = NULL, y = NULL) +
    scaling +
    theme(legend.position = "top",
          panel.background = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.margin = unit(0, "lines"),
          plot.margin = unit(c(0, 0, 0, 0), "mm"),
          axis.ticks = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.length = unit(0, "null"),
          axis.ticks.margin = unit(0, "null")) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  p <- p + facet_wrap(~ source, ncol = 2)
  p
}

plotMapC5 <- function(lon, lat, mapColor, scaleName, source, Combine, minZ, maxZ) {
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source, Combine = Combine)
  df$mapColor <- with(df, ifelse(mapColor < minZ, minZ, mapColor))
  df$mapColor <- with(df, ifelse(mapColor > maxZ, maxZ, mapColor))
  scaling <- scale_colour_gradientn(colours = matlab.like(64), limits = c(minZ, maxZ))
  p <- ggmap(map, extent = "device") +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1/nCombines), alpha = I(1)) +
    labs(x = NULL, y = NULL) +
    scaling +
    theme(legend.position = "none",
          panel.background = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.margin = unit(0, "lines"),
          plot.margin = unit(c(0, 0, 0, 0), "mm"),
          axis.ticks = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.length = unit(0, "null"),
          axis.ticks.margin = unit(0, "null")) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  p <- p + facet_wrap(Combine ~ source, ncol = 2)
  p
}

plotMapC6 <- function(lon, lat, mapColor, scaleName, source) {
  # for functional settings - change scale from continuous to discrete?
  
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source)
  df <- subset(df, source == " Original")
  
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 5), 
                                    guide = guide_colorbar(barwidth = 10, barheight = 1),
                                    name = "")
  
  p <- ggmap(map, extent = "device") +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1), alpha = I(1)) +
    labs(x = NULL, y = NULL) +
    scaling +
    theme(legend.position = "top",
          panel.background = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.margin = unit(0, "lines"),
          plot.margin = unit(c(0, 0, 0, 0), "mm"),
          axis.ticks = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.length = unit(0, "null"),
          axis.ticks.margin = unit(0, "null")) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  #p <- p + facet_wrap(~ source, ncol = 2)
  p
}


plotMapC7 <- function(lon, lat, mapColor, scaleName, source, Combine, minZ, maxZ) {
  # for functional settings - change scale from continuous to discrete?
  
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source, Combine = Combine)
  df <- subset(df, source == " Original")
  
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 5), 
                                    guide = guide_colorbar(barwidth = 10, barheight = 1),
                                    name = "",
                                    limits = c(minZ, maxZ))
  
  p <- ggmap(map, extent = "device") +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1/nCombines), alpha = I(1)) +
    labs(x = NULL, y = NULL) +
    scaling +
    theme(legend.position = "none",
          panel.background = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.margin = unit(0, "lines"),
          plot.margin = unit(c(0, 0, 0, 0), "mm"),
          axis.ticks = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_blank(),
          axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.ticks.length = unit(0, "null"),
          axis.ticks.margin = unit(0, "null")) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  p <- p + facet_wrap( ~ Combine, ncol = 1)
  p
}

plotMapC3 <- function(lon, lat, mapColor, scaleName, source, Combine) {
  # eliminates Adjusted views
  
  df <- data.frame(lon = lon, lat = lat, mapColor = mapColor, source = source, Combine = Combine)
  df <- subset(df, source == " Original")
  
  #rng0 <- with(subset(df, source == " Original"), quantile(mapColor, c(1- per_conf, per_conf), na.rm = TRUE))
  rng0 <- with(df, quantile(mapColor, c(1- per_conf, per_conf), na.rm = TRUE))
  #rng1 <- with(subset(df, source == "Adjusted") , quantile(mapColor, c(1- per_conf, per_conf), na.rm = TRUE))
  
  #minZ <- min(rng0[1], rng1[1])
  #maxZ <- max(rng0[2], rng1[2])
  #minZ <- rng1[1]
  #maxZ <- rng1[2]
  minZ <- rng0[1]
  maxZ <- rng0[2]
  
  df$mapColor <- with(df, ifelse(mapColor < minZ, minZ, mapColor))
  df$mapColor <- with(df, ifelse(mapColor > maxZ, maxZ, mapColor))
  
  #aes <- eval(substitute(aes(x, y, color = z), list(x = xName, y = yName, z = zName)))
  scaling <- scale_colour_gradientn(colours = matlab.like(64), 
                                    breaks = pretty_breaks(n = 8), 
                                    guide = guide_colorbar(barwidth = 1, barheight = 35),
                                    name = scaleName)
  
  p <- ggmap(map) +
    geom_point(data = df, aes(x = lon, y = lat, color = mapColor), size = I(1), alpha = I(1)) +
    labs(x = "", y = "") +
    scaling +
    theme(axis.ticks = element_blank(), 
          axis.text = element_blank()) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0)) 
  
  #print(p + facet_wrap(~ source, ncol = 1))
  #print(p + facet_wrap(~ source, ncol = 2))
  print(p + facet_wrap(~ source))
  
  if(nCombines > 1) {
    p <- p + facet_grid(source ~ Combine)
    print(p)
  }
}


plotMap <- function(df, lon, lat, mapColor, zMin, zMax, plotTitle) {
  xName <- substitute(lon)
  yName <- substitute(lat)
  zName <- substitute(mapColor)
  
  aes <- eval(substitute(aes(x, y, color = z), list(x = xName, y = yName, z = zName)))
  scaling <- scale_colour_gradientn(colours = matlab.like(64), limits = c(zMin, zMax),
                                    breaks = pretty_breaks(n = 8), 
                                    guide = guide_colorbar(barwidth = 1, barheight = 35))
  p <- ggmap(map) +
    geom_point(data = df, aes, size = I(1), alpha = I(1)) +
    labs(title = plotTitle, x = "", y = "") +
    scaling +
    theme(axis.ticks = element_blank(), 
          axis.text = element_blank()) +
    scale_x_continuous(limits = c(minX, maxX), expand = c(0, 0)) +
    scale_y_continuous(limits = c(minY, maxY), expand = c(0, 0))
  
  print(p)
}

limitRange <- function(x, q) {
  rng <- quantile(x, c(1 - q, q), na.rm = TRUE)
  x <- ifelse(x < rng[1], rng[1], x)
  x <- ifelse(x > rng[2], rng[2], x)
  x
}

addText <- function(varName) {
  op <- par(usr = c(0, 1, 0, 1)) 
  text(1, 1/2, varName, pos = 2) 
  par(op)
}


# http://www.cookbook-r.com/Graphs/Multiple_graphs_on_one_page_(ggplot2)/
# Multiple plot function
#
# ggplot objects can be passed in ..., or to plotlist (as a list of ggplot objects)
# - cols:   Number of columns in layout
# - layout: A matrix specifying the layout. If present, 'cols' is ignored.
#
# If the layout is something like matrix(c(1,2,3,3), nrow=2, byrow=TRUE),
# then plot 1 will go in the upper left, 2 will go in the upper right, and
# 3 will go all the way across the bottom.
#
multiplot <- function(..., plotlist=NULL, file, cols=1, layout=NULL) {
  library(grid)
  
  # Make a list from the ... arguments and plotlist
  plots <- c(list(...), plotlist)
  
  numPlots = length(plots)
  
  # If layout is NULL, then use 'cols' to determine layout
  if (is.null(layout)) {
    # Make the panel
    # ncol: Number of columns of plots
    # nrow: Number of rows needed, calculated from # of cols
    layout <- matrix(seq(1, cols * ceiling(numPlots/cols)),
                     ncol = cols, nrow = ceiling(numPlots/cols))
  }
  
  if (numPlots==1) {
    print(plots[[1]])
    
  } else {
    # Set up the page
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow(layout), ncol(layout))))
    
    # Make each plot, in the correct location
    for (i in 1:numPlots) {
      # Get the i,j matrix positions of the regions that contain this subplot
      matchidx <- as.data.frame(which(layout == i, arr.ind = TRUE))
      
      print(plots[[i]], vp = viewport(layout.pos.row = matchidx$row,
                                      layout.pos.col = matchidx$col))
    }
  }
}
