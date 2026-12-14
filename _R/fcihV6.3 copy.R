# fcihV6.3.R
# Robert A. Stevens
# 06/07/16
# Purpose:  Model FCIH vs. Productivity relationships by crop and model - R2 & R4 all models/crops
#           Model Productivity vs. Yield relationships by crop and model

# Revisions:
# Engine power, fuel in harvest, productivity/yield:
#  
# State 4 and 5 only by region (R2, R4), crop family, and machine type .
#
# Breakdown for R2:
#   1. Chop door state == open (0) = drop (by crop type)
#   2. Chop door state == closed (1) = chop (by crop type)
#      a. Chopper speed 1300-1500
#      b. Chopper speed 2900–3100
#
# Breakdown for R4:
#   1. Crop = canola: 
#      a. chopper speed 2250-2450
#   2. Crop = corn:
#      a. chopper speed 1400-1600
#   3. Crop = soybeans
#      a. chopper speed 2250-2450
#   4. Crop = wheat
#      a. chopper speed 1400-1600
#      b. chopper speed 2250-2450

# To Do:
# 1. Make plots for each crop show S670, S670 & S690 - 10th percentile lines
# 2. Loop through all data files and merge the dataframes ?


# load libraries/packages
library(RODBC)
library(ggplot2)
library(RColorBrewer)
library(dplyr)

# save output files to working directory
setwd("~/")

# define contstants
plotLimit <- 2000000

conn <- odbcConnect("HWX")

# To identify variable names
availData <- sqlQuery(conn, "describe dhvha01.session_epoch_log", believeNRows = FALSE)
availData$col_name

# define 5 crop families
Barley   <- c(2, 43, 44, 45)      
Canola   <- c(3, 17, 37, 38)			
Corn	   <- c(4, 41)					
Soybeans <- c(23)						
Wheat	   <- c(26, 27, 28, 29, 30, 31, 32)
#Popcorn  <- c(15, 16, 42) # (yellow, white), mainly S680
#Oats     <- c(12, 40) # (Euro, Oats), mainly S680
#Sunflow  <- c(24, 25, 34, 35) # (Oil, E Ind, E Oil), mainly S670
#EdiBeans <- c( 5,  8, 11, 47) # Lentils/Navy Beans/Lupins, mainly S680

# define functions
clrs.spec <- colorRampPalette(rev(brewer.pal(11, "Spectral")))
clrs.hcl <- function(n) {
  hcl(h = seq(230, 0, length.out = n), 
      c = 60, l = seq(10, 90, length.out = n), 
      fixup = TRUE)
}

processData <- function(rawData) {
  cat("Original data frame dimensions =", dim(rawData), "\n")
  
  # remove fcih = NA and pro = NA
  rawData <- subset(rawData, !is.na(pro) & !is.na(fcih)) 
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # make sure no zeros in the data, since ln(0) = -Inf
  rawData <- subset(rawData, fcih != 0) # remove them
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # remove fcih values = 10 - messes with the fit
  rawData <- subset(rawData, fcih != 10) # remove them
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # assign crop family - N/A with changes on 06/07/16
  #rawData$crop <- rep(NA, length(rawData$hmcid))
  #rawData$crop[rawData$hmcid %in% Barley  ] <- "Barley"
  #rawData$crop[rawData$hmcid %in% Canola  ] <- "Canola"
  #rawData$crop[rawData$hmcid %in% Corn    ] <- "Corn"
  #rawData$crop[rawData$hmcid %in% Soybeans] <- "Soybeans"
  #rawData$crop[rawData$hmcid %in% Wheat   ] <- "Wheat"
  #rawData$crop[rawData$hmcid %in% Popcorn ] <- "Popcorn"
  #rawData$crop[rawData$hmcid %in% Oats    ] <- "Oats"
  #rawData$crop[rawData$hmcid %in% Sunflow ] <- "Sunflow"
  #rawData$crop[rawData$hmcid %in% EdiBeans] <- "EdiBeans"
  
  print(table(rawData$crop, useNA = "ifany"))

  rawData$model <- with(rawData, substr(serialnumber, 4, 7))
  fileModels <- sort(unique(rawData$model))
  
  for(i in seq_along(fileModels)) {
  
    modelData <- subset(rawData, model == fileModels[i])
    modelCrops <- sort(unique(modelData$crop))
    print(modelCrops)
    
    for(j in seq_along(modelCrops)) {

      subData <- subset(modelData, model == fileModels[i] & crop == modelCrops[j])
      cat("Model =", fileModels[i], ", Crop =", modelCrops[j], ", dim =", dim(subData), "\n")
        
      # check if dim[1] = 0 before processsing, and if so, skip
      
      if(dim(subData)[1] > 3) {
        
        plotRegion <- unique(subData$region)
        plotTitle <- paste(plotRegion, fileModels[i], modelCrops[j])
        plotFile  <- gsub(" ", "_", plotTitle)
      
        subData.lm  <- lm(log(fcih) ~ log(pro), data = subData)
        
        x <- subData$pro
        y <- predict(subData.lm, newdata = data.frame(pro = x), interval = "prediction", level = 0.95)
        
        subData$fit <- exp(y[, 1])
        subData$lcb <- exp(y[, 2])
      
        subData$Distance <- with(subData, fcih - lcb)
      
        perc2 <- round(with(subset(subData, region == "R2"), quantile(Distance, probs = seq(0.1, 1, 0.1), type = 6, na.rm = TRUE)), 2)
        perc4 <- round(with(subset(subData, region == "R4"), quantile(Distance, probs = seq(0.1, 1, 0.1), type = 6, na.rm = TRUE)), 2)
      
        df <- data.frame(region   = plotRegion,
                         model    = fileModels[i],
                         crop     = modelCrops[j],
                         combines = length(unique(subData$serialnumber)),
                         n        = dim(subData)[1],
                         b0       = subData.lm$coeff[1] + qnorm(0.025)*summary(subData.lm)$sigma,
                         b1       = subData.lm$coeff[2],
                         below    = 100*length(subData$fcih[subData$fcih < subData$lcb])/length(subData$fcih),
                         proMin   = min(subData$pro),
                         proMax   = max(subData$pro),
                         R2p10    = perc2[1],
                         R2p20    = perc2[2],
                         R2p30    = perc2[3],
                         R2p40    = perc2[4],
                         R2p50    = perc2[5],
                         R2p60    = perc2[6],
                         R2p70    = perc2[7],
                         R2p80    = perc2[8],
                         R2p90    = perc2[9],
                         R2p100   = perc2[10],                        
                         R4p10    = perc4[1],
                         R4p20    = perc4[2],
                         R4p30    = perc4[3],
                         R4p40    = perc4[4],
                         R4p50    = perc4[5],
                         R4p60    = perc4[6],
                         R4p70    = perc4[7],
                         R4p80    = perc4[8],
                         R4p90    = perc4[9],
                         R4p100   = perc4[10], row.names = NULL)
        if(i == 1 & j == 1) result <- df
        else result <- rbind(result, df)
      
        # make sure plots are not too big - otherwise takes too long to finish
        if(dim(subData)[1] > plotLimit) subData <- sample_n(subData, plotLimit)
        
        p <- ggplot(aes(x = pro, y = fcih), data = subData) +
          theme_bw() +
          stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
          scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
          geom_line(aes(pro, fit, color = "50%") , size = 1) +  
          geom_line(aes(pro, lcb, color = "2.5%"), size = 1) +
          labs(title = plotTitle, x = "Productivity (t/h)", y = "Fuel Consumption In Harvest (l/t)") +
          scale_x_continuous(expand = c(0, 0)) +
          scale_y_continuous(expand = c(0, 0), lim = c(0, 20)) +
          theme(legend.title = element_blank())
        print(p)
        ggsave(file = paste0(plotFile, ".png"))
      
        histMin <- floor(with(subData, quantile(Distance, probs = 0.001, type = 6, na.rm = TRUE)))
        histMax <- ceiling(with(subData, quantile(Distance, probs = 0.99, type = 6, na.rm = TRUE)))
      
        subData$region <- as.factor(subData$region)
            
        p <- ggplot(subData, aes(x = Distance, group = region)) + 
          geom_density(aes(fill = region, color = region), alpha = 0.5) + 
          labs(title = plotTitle, x = "Distance") +
          geom_vline(xintercept = 0, color = "black") +
          scale_x_continuous(expand = c(0, 0), lim = c(histMin, histMax)) +
          scale_y_continuous(expand = c(0, 0))
        print(p)
        ggsave(file = paste0(plotFile, "Density.png"))
      }
    }
  }
  result
}


# merge all data and then make subsets based on Region and CDS

allData <- sqlQuery(conn, 
  "SELECT serialnumber, hmcid, fcih, pro, ms, cds, chs, region, data_year, yield
   FROM   dhvha01.session_epoch_log
   WHERE  ms IN (4, 5)", believeNRows = FALSE)

dim(allData) # 40,333,452 on 05/10/16 and 06/07/16

# added 06/07/16
allData$crop <- rep(NA, length(allData$hmcid))
allData$crop[allData$hmcid %in% Barley  ] <- "Barley"
allData$crop[allData$hmcid %in% Canola  ] <- "Canola"
allData$crop[allData$hmcid %in% Corn    ] <- "Corn"
allData$crop[allData$hmcid %in% Soybeans] <- "Soybeans"
allData$crop[allData$hmcid %in% Wheat   ] <- "Wheat"

r2Data <- subset(allData, region == "R2")
r4Data <- subset(allData, region == "R4")

# Breakdown for R2:
#   1. Chop door state == open (0) = drop (by crop type)

r2Data1 <- subset(r2Data, cds == 0)
dim(r2Data1)
with(r2Data1, table(cds))

str(r2Data1)
summary(r2Data1$fcih)

with(r2Data1, table(crop, is.na(fcih)))

tab <- processData(r2Data1)
tab
write.csv(tab, "R2fcih1.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten

# Breakdown for R2:
#   2. Chop door state == closed (1) = chop (by crop type)
#      a. Chopper speed 1300-1500

r2Data2 <- subset(r2Data, cds == 1)

r2Data2a <- subset(r2Data2, 1300 <= chs & chs <= 1500)
dim(r2Data2a)
with(r2Data2a, table(cds))
with(r2Data2a, summary(chs))

tab <- processData(r2Data2a)
tab
write.csv(tab, "R2fcih2a.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten

# Breakdown for R2:
#   2. Chop door state == closed (1) = chop (by crop type)
#      b. Chopper speed 2900 – 3100

r2Data2b <- subset(r2Data2, 2900 <= chs & chs <= 3100)
dim(r2Data2b)
with(r2Data2b, table(cds))
with(r2Data2b, summary(chs))

tab <- processData(r2Data2b)
tab
write.csv(tab, "R2fcih2b.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten

r4Data$crop <- rep(NA, length(r4Data$hmcid))
r4Data$crop[r4Data$hmcid %in% Barley  ] <- "Barley"
r4Data$crop[r4Data$hmcid %in% Canola  ] <- "Canola"
r4Data$crop[r4Data$hmcid %in% Corn    ] <- "Corn"
r4Data$crop[r4Data$hmcid %in% Soybeans] <- "Soybeans"
r4Data$crop[r4Data$hmcid %in% Wheat   ] <- "Wheat"

# Breakdown for R4:
#   1. Crop = canola: 
#      a. chopper speed 2250-2450

r4Data1a <- subset(r4Data, crop == "Canola" & 2250 <= chs & chs <= 2450)
dim(r4Data1a)
with(r4Data1a, table(crop))
with(r4Data1a, summary(chs))

tab <- processData(r4Data1a)
tab
write.csv(tab, "R4fcih1a.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten


# Breakdown for R4:
#   2. Crop = corn:
#      a. chopper speed 1400-1600

r4Data2a <- subset(r4Data, crop == "Corn" & 1400 <= chs & chs <= 1600)
dim(r4Data2a)
with(r4Data2a, table(crop))
with(r4Data2a, summary(chs))

tab <- processData(r4Data2a)
tab
write.csv(tab, "R4fcih2a.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten

# Breakdown for R4:
#   3. Crop = soybeans
#      a. chopper speed 2250-2450

r4Data3a <- subset(r4Data, crop == "Soybeans" & 2250 <= chs & chs <= 2450)
dim(r4Data3a)
with(r4Data3a, table(crop))
with(r4Data3a, summary(chs))

tab <- processData(r4Data3a)
tab
write.csv(tab, "R4fcih3a.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten


# Breakdown for R4:
#   4. Crop = wheat
#      a. chopper speed 1400-1600

r4Data4a <- subset(r4Data, crop == "Wheat" & 1400 <= chs & chs <= 1600)
dim(r4Data4a)
with(r4Data4a, table(crop))
with(r4Data4a, summary(chs))

tab <- processData(r4Data4a)
tab
write.csv(tab, "R4fcih4a.csv", row.names = FALSE)

# download and put plots in PPT before they get overwritten


# Breakdown for R4:
#   4. Crop = wheat
#      b. chopper speed 2250-2450

r4Data4b <- subset(r4Data, crop == "Wheat" & 2250 <= chs & chs <= 2450)
dim(r4Data4b)
with(r4Data4b, table(crop))
with(r4Data4b, summary(chs))

tab <- processData(r4Data4b)
tab
write.csv(tab, "R4fcih4b.csv", row.names = FALSE)

# check for S660 - they never showed up in the table and graphs

s660Data <- sqlQuery(conn, 
  "SELECT serialnumber, ms, region, data_year
   FROM   dhvha01.session_epoch_log
   WHERE  serialnumber LIKE '%S660%'", believeNRows = FALSE)

str(s660Data)

with(s660Data, table(serialnumber, ms))

str(allData)

with(allData, table(substr(serialnumber, 4, 7), is.na(fcih)))
with(allData, table(substr(serialnumber, 4, 7), hmcid))
with(allData, table(substr(serialnumber, 4, 7), is.na(pro)))

with(allData, table(substr(serialnumber, 4, 7), cds))
with(allData, table(substr(serialnumber, 4, 7), region))
with(allData, table(substr(serialnumber, 4, 7), data_year))

with(subset(r4Data, substr(serialnumber, 4, 7) == "S660"), table(chs)) # all zeros!

# Breakdown for R4 S660 (2):
#   5. Crop = all
#      a. chopper speed all 0

r4Data5a <- subset(r4Data, substr(serialnumber, 4, 7) == "S660")
dim(r4Data5a)
with(r4Data5a, table(crop))
with(r4Data5a, summary(chs))

tab <- processData(r4Data5a)
tab
write.csv(tab, "R4fcih5a.csv", row.names = FALSE)


# look at modeling Yield (x) vs. Pro (y) – straight line vs. S curve?

dim(r4Data5a)
str(r4Data5a)

qplot(yield, pro, data = r4Data5a, alpha = I(1/10), size = I(1/10)) + 
  facet_wrap(~ crop) +
  geom_smooth()


modelData <- function(rawData) {
  cat("Original data frame dimensions =", dim(rawData), "\n")
  
  # remove yield = NA and pro = NA
  rawData <- subset(rawData, !is.na(pro) & !is.na(yield)) 
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # make sure no zeros in the data, since ln(0) = -Inf
  #rawData <- subset(rawData, fcih != 0) # remove them
  #cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # remove fcih values = 10 - messes with the fit
  #rawData <- subset(rawData, fcih != 10) # remove them
  #cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  print(table(rawData$crop, useNA = "ifany"))
  
  rawData$model <- with(rawData, substr(serialnumber, 4, 7))
  fileModels <- sort(unique(rawData$model))
  
  for(i in seq_along(fileModels)) {
    
    modelData <- subset(rawData, model == fileModels[i])
    modelCrops <- sort(unique(modelData$crop))
    print(modelCrops)
    
    for(j in seq_along(modelCrops)) {
      
      subData <- subset(modelData, model == fileModels[i] & crop == modelCrops[j])
      cat("Model =", fileModels[i], ", Crop =", modelCrops[j], ", dim =", dim(subData), "\n")
      
      # check if dim[1] = 0 before processsing, and if so, skip
      
      if(dim(subData)[1] > 3) {
        
        plotRegion <- unique(subData$region)
        plotTitle <- paste(plotRegion, fileModels[i], modelCrops[j])
        plotFile  <- gsub(" ", "_", plotTitle)
        
        #subData.lm  <- lm(log(fcih) ~ log(pro), data = subData)
        
        #x <- subData$pro
        #y <- predict(subData.lm, newdata = data.frame(pro = x), interval = "prediction", level = 0.95)
        
        #subData$fit <- exp(y[, 1])
        #subData$lcb <- exp(y[, 2])
        
        #subData$Distance <- with(subData, fcih - lcb)
        
        #perc2 <- round(with(subset(subData, region == "R2"), quantile(Distance, probs = seq(0.1, 1, 0.1), type = 6, na.rm = TRUE)), 2)
        #perc4 <- round(with(subset(subData, region == "R4"), quantile(Distance, probs = seq(0.1, 1, 0.1), type = 6, na.rm = TRUE)), 2)
        
        #df <- data.frame(region   = plotRegion,
        #                 model    = fileModels[i],
        #                 crop     = modelCrops[j],
        #                 combines = length(unique(subData$serialnumber)),
        #                 n        = dim(subData)[1],
        #                 b0       = subData.lm$coeff[1] + qnorm(0.025)*summary(subData.lm)$sigma,
        #                 b1       = subData.lm$coeff[2],
        #                 below    = 100*length(subData$fcih[subData$fcih < subData$lcb])/length(subData$fcih),
        #                 proMin   = min(subData$pro),
        #                 proMax   = max(subData$pro),
        #                 R2p10    = perc2[1],
        #                 R2p20    = perc2[2],
        #                 R2p30    = perc2[3],
        #                 R2p40    = perc2[4],
        #                 R2p50    = perc2[5],
        #                 R2p60    = perc2[6],
        #                 R2p70    = perc2[7],
        #                 R2p80    = perc2[8],
        #                 R2p90    = perc2[9],
        #                 R2p100   = perc2[10],                        
        #                 R4p10    = perc4[1],
        #                 R4p20    = perc4[2],
        #                 R4p30    = perc4[3],
        #                 R4p40    = perc4[4],
        #                 R4p50    = perc4[5],
        #                 R4p60    = perc4[6],
        #                 R4p70    = perc4[7],
        #                 R4p80    = perc4[8],
        #                 R4p90    = perc4[9],
        #                 R4p100   = perc4[10], row.names = NULL)
        #if(i == 1 & j == 1) result <- df
        #else result <- rbind(result, df)
        
        # make sure plots are not too big - otherwise takes too long to finish
        if(dim(subData)[1] > plotLimit) subData <- sample_n(subData, plotLimit)
        
        p <- ggplot(aes(x = yield, y = pro), data = subData) +
          theme_bw() +
          stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
          scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
          geom_smooth(method = "loess", span = 0.25) +
          labs(title = plotTitle, x = "Yield (t/ha)", y = "Productivity (t/hr)") +
          scale_x_continuous(expand = c(0, 0)) +
          #scale_y_continuous(expand = c(0, 0), lim = c(0, 20)) +
          scale_y_continuous(expand = c(0, 0)) +
          theme(legend.title = element_blank())
        print(p)
        #ggsave(file = paste0(plotFile, ".png"))
        
        #histMin <- floor(with(subData, quantile(Distance, probs = 0.001, type = 6, na.rm = TRUE)))
        #histMax <- ceiling(with(subData, quantile(Distance, probs = 0.99, type = 6, na.rm = TRUE)))
        
        #subData$region <- as.factor(subData$region)
        
        #p <- ggplot(subData, aes(x = Distance, group = region)) + 
        #  geom_density(aes(fill = region, color = region), alpha = 0.5) + 
        #  labs(title = plotTitle, x = "Distance") +
        #  geom_vline(xintercept = 0, color = "black") +
        #  scale_x_continuous(expand = c(0, 0), lim = c(histMin, histMax)) +
        #  scale_y_continuous(expand = c(0, 0))
        #print(p)
        #ggsave(file = paste0(plotFile, "Density.png"))
      }
    }
  }
  #result
}

modelData(r4Data5a)
