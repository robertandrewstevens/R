# FuncSetV1.0.R
# Robert A. Stevens
# 12/09/15
# Purpose:  Verify functional settings report from ISE

#Average Functional Settings					
#  Avg Rotor Speed	(RPM) - rs - mean(rs)
#  Avg Threshing Clearance (mm) - ts - mean(ts)
#  Avg Vane Position	- vs - mean(vs)
#  Avg Fan Speed (RPM)	- cfs - mean(cfs) ??? see e-mails
#  Avg Chaffer Setting	(mm) - cs - mean(cs)
#  Avg Sieve Setting (mm) - ss - mean(ss)
#
#Setting Changes/10 Sep Hr					
#  Rotor Speed	(RPM) - rs - sum(change(rs) > threshold)*(10/she)
#  Threshing Clearance (mm) - ts - sum(change(ts) > threshold)*(10/she)
#  Separator Vane State - vs - sum(change(vs) > threshold)*(10/she)
#  Fan Speed (RPM)	- cfs - sum(change(cfs) > threshold)*(10/she) ??? see e-mails
#  Chaffer Spacing	(mm) - cs - sum(change(cs) > threshold)*(10/she)
#  Sieve Spacing (mm) - ss - sum(change(ss) > threshold)*(10/she)
#
#Average Setting Adjustment					
#  Rotor Speed	(RPM) - rs - mean(change(rs))
#  Threshing Clearance (mm) - ts - mean(change(ts))
#  Separator Vane State - vs - mean(change(vs))
#  Fan Speed (RPM)	- cfs - mean(change(cfs)) ??? see e-mails
#  Chaffer Spacing	(mm) - cs - mean(change(cs))
#  Sieve Spacing (mm) - ss - mean(change(ss))


# load libraries/packages
library(RODBC)


# constants
sph <- 60^2  # Seconds Per Hour


setwd("~/")

conn <- odbcConnect("HWX")

# To indentify variable names
#availData <- sqlQuery(conn, "describe dhvha01.wds_full_processed_output", believeNRows = FALSE)
availData <- sqlQuery(conn, "describe dhvha01.session_epoch_log", believeNRows = FALSE)
str(availData)
availData$col_name

allData <- sqlQuery(conn, 
                    "SELECT *
                    FROM   dhvha01.session_epoch_log
                    WHERE  serialnumber IN ('1H0S680SCD0765108')", 
                    believeNRows = FALSE)

head(names(allData))

#DFnames <- names(allData)
#DFnames <- gsub("wds_full_processed_output.", "", DFnames)
#names(allData) <- DFnames

#str(allData)
table(allData$field)

HA <- subset(allData, field == "C_S_6")

table(as.character(HA$field)) # just to check - 9573 values on 12/09/15


HA$DateTime <-with(HA, .POSIXct(ISOdatetime(gpsy, gpsm, gpsd, gpsh, gpsmi, gpss, tz = "GMT"), tz = "America/Chicago"))
HA <- arrange(HA, DateTime)
HA$VIN <- as.factor(HA$serialnumber)
HA$Combine <- rep("", length(HA$VIN))

HA$Combine[HA$VIN == '1H0S680SCD0765108'] <- 'Danielski #10'

HA$crop <- rep(NA, length(HA$hmcid))
HA$crop[HA$hmcid %in% Barley  ] <- "Barley"
HA$crop[HA$hmcid %in% Canola  ] <- "Canola"
HA$crop[HA$hmcid %in% Corn    ] <- "Corn"
HA$crop[HA$hmcid %in% Soybeans] <- "Soybeans"
HA$crop[HA$hmcid %in% Wheat   ] <- "Wheat"
HA$crop[HA$hmcid %in% Popcorn ] <- "Popcorn"
HA$crop[HA$hmcid %in% Oats    ] <- "Oats"
HA$crop[HA$hmcid %in% Sunflow ] <- "Sunflow"
HA$crop[HA$hmcid %in% EdiBeans] <- "EdiBeans"

table(HA$crop)

my.summary <- function(my.data, threshold, hours) {
  # input:   a vector of values, threshold to detect change, sep hours
  digits <- 1
  Average <- round(mean(my.data, na.rm = TRUE), digits)
  Delta <- c(0, diff(my.data))
  Change <- ifelse(abs(Delta) >= threshold, 1, 0)
  Changes <- sum(Change, na.rm = TRUE)
  Changes <- round(10*Changes/hours, digits)
  avgAdj <- round(mean(Delta, na.rm = TRUE), digits)
  data.frame(Average, Changes, avgAdj)
}

SHE <- sum(HA$se == 1, na.rm = TRUE)/sph

#  Rotor Speed	(RPM) - rs
my.summary(HA$rs, 2, SHE)
#  Threshing Clearance (mm) - ts 
my.summary(HA$ts, 2, SHE)
#  Separator Vane State - vs 
my.summary(HA$vs, 1, SHE)
#  Fan Speed (RPM)	- cfs 
my.summary(HA$cfs, 2, SHE)
#  Chaffer Spacing	(mm) - cs 
my.summary(HA$cs, 2, SHE)
#  Sieve Spacing (mm) - ss 
my.summary(HA$ss, 2, SHE)
