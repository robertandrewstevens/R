# dataQualityV2.0.R
# Robert A. Stevens
# 03/30/15
# Purpose:  Identify and/or investigate data quality issus with Summary Report.
#           See "Summary report corrections" e-mail sent by Dohn on 3/22/15 @ 6:30 PM.  

# Revisions:
# 1. Change from GPS Speed (gpssp) to Grain Productivity (pro)

# TO DO:
# 1. 


library(RODBC)
library(doBy)


# Read merged data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name


# 3/22/15 e-mail:  Unrealistic engineering unit values
# Unrealistic grain productivities are highlighted in red and should be removed from the data sets.

# BEFORT #15  S670	Agri northwest	Eureka	311	Wheat	73
# BEFORT #15	S670	Agri northwest	Eureka	404	Wheat	62
# BEFORT #15	S670	Agri northwest	Eureka	408	Wheat	62
# BEFORT #15	S670	Agri northwest	Eureka	414	Wheat	62
# BEFORT #15	S670	Agri northwest	Eureka	415	Wheat	67
# BEFORT #15	S670	Agri northwest	Eureka	812	Wheat	54
# BEFORT #15	S670	Agri northwest	Eureka	813	Wheat	42
# BEFORT #15	S670	Agri northwest	Eureka	824	Wheat	58

# FREDERICK #5  S670	Ryan Stapleton	Ryan	C3	Wheat	70
# FREDERICK #5	S670	Ryan Stapleton	Ryan	K3	Wheat	57
# FREDERICK #5	S670	Ryan Stapleton	Ryan	M9	Wheat	77
# FREDERICK #5	S670	Ryan Stapleton	Ryan	SF2	Wheat	76


# 3/24/15 1-on-1:  Grain productivity are too high for Premier and Querfurt
# High lighted values that are off – investigate 
# Client:  Ryan Stapleton – wheat, but would be OK if corn
# Befort # 15 Farm = Eureka (wheat, but could be corn?) 
# If can’t figure that out, we will throw them out – tainting the other results

# 1. FREDERICK #5 (1H0S670SCE0765654) S670  Ryan Stapleton	Ryan

# select Frederick # 5
fileData <- sqlQuery(conn, "SELECT *
                            FROM wds_full_processed_output
                            WHERE serialnumber = '1H0S670SCE0765654'", believeNRows = FALSE)
dim(fileData) # 1072102 records

class(fileData$client) # factor
class(fileData$farm) # factor
class(fileData$field) # factor
class(fileData$hmcid) # integer
class(fileData$sessionid) # factor

fileData$client     <- as.character(fileData$client)
fileData$farm       <- as.character(fileData$farm) 
fileData$field      <- as.character(fileData$field) 
fileData$sessionid  <- as.character(fileData$sessionid) 

with(fileData, table(client)) # Ryan Stapleton 68771
with(fileData[fileData$client == "Ryan Stapleton", ], table(farm))   # Ryan 68771
with(fileData[fileData$client == "Ryan Stapleton", ], table(field))  # 5, but 1 only had 27 epochs (C5)
with(fileData[fileData$client == "Ryan Stapleton", ], table(field, hmcid))  # all 28 (Wheat)


summaryBy(pro ~ field, 
          data = fileData[fileData$client == "Ryan Stapleton" & (fileData$ms  == 4 | fileData$ms  == 5), ], 
          FUN = function(x) {mean(x, na.rm = TRUE)}) # matches report

# check sessions

with(fileData[fileData$client == "Ryan Stapleton", ], table(sessionid, field))  # lots os small/tiny sessions!

# check if could be Corn???
# can't see anything to suggest it's not wheat in the CSV files
# but the report seems to suggest those are very large values, so recalcuate average by CFF and plot again
# first check Befort # 15

# 2. BEFORT #15 (1H0S670SVE0765266) S670  Agri northwest	Eureka

# select BEFORT #15
fileData <- sqlQuery(conn, "SELECT *
                            FROM wds_full_processed_output
                     WHERE serialnumber = '1H0S670SVE0765266'", believeNRows = FALSE)
dim(fileData) # 879531 records

fileData$client     <- as.character(fileData$client)
fileData$farm       <- as.character(fileData$farm) 
fileData$field      <- as.character(fileData$field) 
fileData$sessionid  <- as.character(fileData$sessionid) 

with(fileData, table(client)) # Agri northwest 380026
with(fileData[fileData$client == "Agri northwest", ], table(farm))   # Eureka 380026
with(fileData[fileData$client == "Agri northwest", ], table(field))  # 11, but 3 less that 3600 epochs
with(fileData[fileData$client == "Agri northwest", ], table(field, hmcid))  # all 28 (Wheat)


summaryBy(pro ~ field, 
          data = fileData[fileData$client == "Agri northwest" & (fileData$ms  == 4 | fileData$ms  == 5), ], 
          FUN = function(x) {mean(x, na.rm = TRUE)}) # matches report except
# field 311 @ 71.41728 -> 71 != 73 on report - strange

# check sessions

with(fileData[fileData$client == "Agri northwest", ], table(sessionid, field))  # lots os small/tiny sessions!



# 3. look at all wheat data to confirm Summary Report:  Frederick 5 and Befort 15 have outliers?
# Wheat <- c(26, 27, 28, 29, 30, 31, 32)

# select field with issue
fileData <- sqlQuery(conn, "SELECT *
                            FROM wds_full_processed_output
                            WHERE hmcid = 26 OR
                                  hmcid = 27 OR
                                  hmcid = 28 OR
                                  hmcid = 29 OR
                                  hmcid = 30 OR
                                  hmcid = 31 OR
                                  hmcid = 32", believeNRows = FALSE)


fileData$VCFF <- with(fileData, paste(serialnumber, client, farm, field))


gpTable <- summaryBy(pro ~ VCFF, 
                     data = fileData[fileData$ms  == 4 | fileData$ms  == 5, ], 
                     FUN = function(x) {mean(x, na.rm = TRUE)}) # 

str(gpTable)
head(gpTable) # 1st 6 values match report
names(gpTable) <- c("VCFF", "pro")

fileData$factory <- substr(fileData$VCFF, 2, 2)

table(fileData$factory)

fileData$factory[fileData$factory == "A"] <- NA

plotData <- fileData[!is.na(fileData$factory), ]

ggplot(plotData[plotData$ms  == 4 | plotData$ms  == 5, ], aes(x = pro, color = factory)) + 
  geom_density(size = I(1), adjust = I(3/2)) + # play with "size" and "adjust" to avoid overlap
  labs(title = "Wheat Grain Productivity with Factory (H vs. Z) overlaid", x = "Grain Productivity (t/h)") +
  geom_hline(yintercept=0, color = "light grey", size = I(1)) + # or geom_hline(yintercept=0, color = "white", size = I(1)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))


gpTable$factory <- substr(gpTable$VCFF, 2, 2)
table(gpTable$factory)
gpTable$factory[gpTable$factory == "A"] <- NA
table(gpTable$factory)
plotData <- gpTable[!is.na(gpTable$factory), ]


ggplot(plotData, aes(x = pro, color = factory)) + 
  geom_density(size = I(1), adjust = I(3/2)) + # play with "size" and "adjust" to avoid overlap
  labs(title = "CFF Average Wheat Grain Productivity with Factory (H vs. Z) overlaid", x = "Grain Productivity (t/h)") +
  geom_hline(yintercept=0, color = "light grey", size = I(1)) + # or geom_hline(yintercept=0, color = "white", size = I(1)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))


# 1. FREDERICK #5 (1H0S670SCE0765654) S670  Ryan Stapleton  Ryan

gpTable[substr(gpTable$VCFF, 1, 17) == '1H0S670SCE0765654', ]
gpTable[substr(gpTable$VCFF, 1, 37) == '1H0S670SCE0765654 Ryan Stapleton Ryan', ]


# 2. BEFORT #15 (1H0S670SVE0765266) S670  Agri northwest  Eureka

gpTable[substr(gpTable$VCFF, 1, 17) == '1H0S670SVE0765266', ]
gpTable[substr(gpTable$VCFF, 1, 39) == '1H0S670SVE0765266 Agri northwest Eureka', ]

