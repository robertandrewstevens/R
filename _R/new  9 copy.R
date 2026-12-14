# feed5PercentileV1.R
# Robert A. Stevens
# 04/07/15
# Purpose:  Estimate 5%-ile and lcb/ucb for Feed5 

# Revisions:
# 1. 

# TO DO:
# 1. 

library(RODBC)
library(doBy)

# Constants
minSepHr     <- 1     # minimum Separator Hours to use in calculations 
minDist      <- 8     # minimum Distance (km) to use in calculations:  1 hr x 5 mph x 1.6 km/mi = 8 km

# Read merged data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# select Premier combines to start
# later select model and crop family (need to define all 5)
allData <- sqlQuery(conn, "SELECT serialnumber, hmcid, gpsy, gpsm, gpsd, pro
                           FROM   wds_full_processed_output
                           WHERE  ms =  5", believeNRows = FALSE)

fileData <- allData
dim(fileData) # [1] 50,244,839 in ms = 5

# define model
fileData$model <- substr(fileData$serialnumber, 4, 7)
table(fileData$model)
#     S670     S680    S690 
# 13629473 25297398 9988412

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
table(fileData$crop, useNA = "ifany")
# Barley   Canola     Corn Soybeans    Wheat     <NA> 
# 427437  5633642 18230784  5434274 18072178  2446524 


fileData$Date <- with(fileData, paste(gpsy, gpsm, gpsd, sep = "-"))
# fix dates (as.Date) so 2014-7-8 -> 2014-07-08
fileData$Date <- as.Date(fileData$Date, "%Y-%m-%d")

fileModels <- sort(unique(fileData$model))
fileModels
fileCrops  <- sort(unique(fileData$crop))
fileCrops

q <- 0.05 # 5th percentile

# https://stat.ethz.ch/pipermail/r-help/2007-February/124958.html

q.CI <- function(x, p, P){
  # x is the sample, p (0<p<1) the quantile, P the confidence level
  # x[r] is the lower limit, x[s] the upper limit, of the CI
  x <- sort(x)
  n <- length(x)
  s <- min(which(pbinom((0:n), n, p) >= 1 - (1 - P)/2))
  r <- max(which(pbinom((0:n), n, p) <= (1 - P)/2))
  c(x[r], x[s])
}


Feed5 <- summaryBy(pro ~ serialnumber + Date, data = fileData, 
                   FUN = function(x) {mean(x, na.rm = TRUE)})
str(fileData)
str(Feed5)
head(Feed5)

for(i in 1:length(fileModels)) {
  for(j in 1:length(fileCrops)) {
    cat("Model =", fileModels[i], "Crop =", fileCrops[j], "\n")
    subsetData <- subset(fileData, model == fileModels[i] & crop == fileCrops[j])

    Feed5 <- summaryBy(pro ~ serialnumber + Date, data = subsetData, 
                       FUN = function(x) {mean(x, na.rm = TRUE)})
    names(Feed5) <- c("serialnumber", "Date", "Feed5")
        
    #print(summary(Feed5))
    #print(cbind(length(Feed5), quantile(Feed5, q), q.CI(Feed5, q, 0.90)[1], q.CI(Feed5, q, 0.90)[2]))
    
    p5CI <- q.CI(Feed5, q, 0.90)
    
    Feed5Sum <-summary(Feed5)
        
    df <- data.frame(model = fileModels[i],
                     crop  = fileCrops[j],
                     num   = length(Feed5),
                     min   = round(Feed5Sum[1], 2),
                     p5    = round(quantile(Feed5, q), 2),
                     lcb   = round(p5CI[1], 2),
                     ucb   = round(p5CI[2], 2),
                     p25   = round(Feed5Sum[2], 2),
                     p50   = round(Feed5Sum[3], 2),
                     Avg   = round(Feed5Sum[4], 2),
                     p75   = roundFeed5Sum[5], 2),
                     max   = round(Feed5Sum[6], 2), row.names = NULL)
    
    if(i == 1 & j == 1) result <- df
    else result <- rbind(result, df)
  

  }
}
result


for(i in 1:length(fileModels)) {
  for(j in 1:length(fileCrops)) {
    subsetData <- subset(fileData, model == fileModels[i] & crop == fileCrops[j])
    #cat("Model =", fileModels[i], "Crop =", fileCrops[j], "\n")
    
    Fuel7 <- summaryBy(fc ~ serialnumber + Date, data = subsetData, 
                       FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
    names(Fuel7) <- c("serialnumber", "Date", "Fuel")
    
    Dist7 <- summaryBy(gpssp ~ serialnumber + Date, data = subsetData, 
                       FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
    names(Dist7) <- c("serialnumber", "Date", "Dist")
    
    Fuel7$Dist <- Dist7$Dist
    Feed5 <- with(Fuel7[Fuel7$Dist > 0.04, ], Fuel/Dist)
    
    #print(summary(Feed5))
    #print(cbind(length(Feed5), quantile(Feed5, q), q.CI(Feed5, q, 0.90)[1], q.CI(Feed5, q, 0.90)[2]))
        
    rateSum <-summary(Feed5)
    
    y <- sort(Feed5)
    
    N <- length(y)
    Rq <- q*(N + 1) # Rank of q
    
    Rq1 <- max(1, floor(Rq)) # Rank of previous q integer
    Rq2 <- ifelse(Rq1 == 1, 2, ceiling(Rq)) # Rank of next q integer
    rem <- ifelse(Rq > 1, Rq - Rq1, Rq) # remainder
    
    Pq1 <- y[Rq1]
    Pq2 <- y[Rq2]
    
    mu <- N*q
    sigma2 <- N*q*(1 - q)
    sigma <- sqrt(sigma2)
    
    lcb <- max(1, mu + qnorm(0.05)*sigma) #  5% lcb
    ucb <- ifelse(lcb == 1, 2, mu + qnorm(0.95)*sigma) # 95% ucb
    
    df <- data.frame(model = fileModels[i],
                     crop  = fileCrops[j],
                     num   = N,
                     min   = round(rateSum[1], 2),
                     p5    = round((1 - rem)*Pq1 + rem*Pq2, 2),
                     lcb   = round(y[ceiling(lcb)], 2),
                     ucb   = round(y[ceiling(ucb)], 2),
                     p25   = round(rateSum[2], 2),
                     p50   = round(rateSum[3], 2),
                     Avg   = round(rateSum[4], 2),
                     p75   = round(rateSum[5], 2),
                     max   = round(rateSum[6], 2), row.names = "")
    
    #if(i == 1 & j == 1) result <- df
    #else result <- rbind(result, df)
    
    print(df)
  }
}

# try rpart data mining to find groups to alleviate the small sample size problem:  model & crop
# see EDA for fuzzy sets


library(rpart)      # Recursive Partitioning data mining routine
library(rpart.plot) # Improves the rpart plots


Fuel7 <- summaryBy(fc ~ serialnumber + Date + crop, data = fileData, 
                   FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
names(Fuel7) <- c("serialnumber", "Date", "crop", "Fuel")

Dist7 <- summaryBy(gpssp ~ serialnumber + Date + crop, data = fileData, 
                   FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
names(Dist7) <- c("serialnumber", "Date", "crop", "Dist")

Fuel7$Dist <- Dist7$Dist
Fuel7$model <- substr(Fuel7$serialnumber, 4, 7)

Fuel7sub <- subset(Fuel7, Dist > 0.04)
Fuel7sub$Rate <- with(Fuel7sub, Fuel/Dist)

set.seed(123)
Rate.rp <- rpart(Rate ~ model + crop, data = Fuel7sub, cp = 1e-3)
plotcp(Rate.rp)

Rate.rpp <- prune(Rate.rp, cp = 0.028)
Rate.rpp

plotTitle <- "Data Mining for Fuel Rate (l/km) by model and crop"
prp(Rate.rpp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", 
    branch.lty = 3, main = plotTitle)


for(i in 1:length(fileModels)) {
  subsetData <- subset(fileData, model == fileModels[i])
    
  Fuel7 <- summaryBy(fc ~ serialnumber + Date, data = subsetData, 
                     FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
  names(Fuel7) <- c("serialnumber", "Date", "Fuel")
    
  Dist7 <- summaryBy(gpssp ~ serialnumber + Date, data = subsetData, 
                     FUN = function(x) {sum(x/60^2, na.rm = TRUE)})
  names(Dist7) <- c("serialnumber", "Date", "Dist")
    
  Fuel7$Dist <- Dist7$Dist
  Feed5 <- with(Fuel7[Fuel7$Dist > 0.04, ], Fuel/Dist)
        
  p5CI <- q.CI(Feed5, q, 0.90)
    
  rateSum <-summary(Feed5)
    
  df <- data.frame(model = fileModels[i],
                   num   = length(Feed5),
                   min   = round(rateSum[1], 2),
                   p5    = round(quantile(Feed5, q), 2),
                   lcb   = round(p5CI[1], 2),
                   ucb   = round(p5CI[2], 2),
                   p25   = round(rateSum[2], 2),
                   p50   = round(rateSum[3], 2),
                   Avg   = round(rateSum[4], 2),
                   p75   = round(rateSum[5], 2),
                   max   = round(rateSum[6], 2), row.names = NULL)
    
  print(df)
}
