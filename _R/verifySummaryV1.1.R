# verifySummaryV1.1.R
# Robert A. Stevens
# 04/07/15
# Purpose:  Verify ISE Summary Reports:
#             "1 - Fleet Sum"
#             "2 - Model Fleet Sum"
#             "3 - Machine Sum"
#           using Querfurt (Wheat) and Premier (Corn and Soy Beans) data

# Revisions:
# 1. Modified for Querfurt (2 combines)
# 2. Modified for any crop
# 3. Removed "magic numbers":  constants within formulas -> defined constants at beginning of script

# TO DO:
# 1. Test with Querfurt Overall and Wheat
# 2. Test with Premier Corn
# 3. Change Propulsion Power values > 160 to NA

library("RODBC")

# constants

sph <- 60^2  # Seconds Per Hour
scf <- 3.6   # Speed to distance Conversion Factor
hcf <- 36000 # Hectares Conversion Factor


# Read data

conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# select 2 Querfurt combines
#allData <- sqlQuery(conn, "SELECT *
#                           FROM   wds_full_processed_output
#                           WHERE  serialnumber = '1Z0S690TEEM093845' OR
#                                  serialnumber = '1Z0S690TCEM093832'", believeNRows = FALSE)
# use DISTINCT to fix multiple occurances of same records in data base problem
#allData <- sqlQuery(conn, " 
#                    SELECT DISTINCT SessionID, mjdOperator, mjdOrg, SerialNumber, Client, Farm, Field, 
#                                    EICCropID, CropYear, DataSource, StTime, mTime, A, AS, ASLH, ASLLH, ASLRH, 
#                                    CB, CDS, CFS, CHS, CM, CO2, CS, CSL, CSP, EH, EP, EPE, ES, FC, FCIH, 
#                                    FEScore, FHR, FLC, FSS, FT, FTE, GLScore, GPScore, GPSD, GPSH, GPSM, GPSMI, 
#                                    GPSS, GPSSP, GPSY, GTFL, HFE, HHP, HHTR, HS, HWI, HWU, IT, IWTU, Lat, Lon, 
#                                    MF, MFU, MS, MSC, OPScore, PE, PFP, PL0, PL1, PLCS, PP, PPD, PRO, PRP, PTR, 
#                                    PUScore, PYE, RDP, RE, RL0, RL1, RS, RSEL, RSL, RTE, RTKA, SE, SELLSC, SF1A,
#                                    SF2A, SHE, SLD, SLLSC, SLRSC, SS, TAL, TLT, TS, TSEL, TSHL, TST, TV, UPD, 
#                                    UR, VS, WS, YCF, Yield, HMCID, DTC, GTF, LOScore, A1F, A1FF, A2F, A2FF, A3F,
#                                    A3FF, A4F, A4FF, A5F, A5FF, A6F, A6FF, RP, region
#                    FROM   wds_full_processed_output
#                    WHERE  serialnumber IN ('1Z0S690TEEM093845','1Z0S690TCEM093832')
#                    ",  believeNRows = FALSE)

allData <- sqlQuery(conn, " 
                    SELECT DISTINCT SerialNumber, Client, Farm, Field, 
                                    ASLH, ASLLH, ASLRH, 
                                    CM, CSL, CSP, EP, FC, FCIH, 
                                    FEScore, GLScore, GPScore, 
                                    GPSSP, HWI, HWU,
                                    MS, OPScore, PL0, PP, PRO,
                                    PUScore, RL0, SE,
                                    SHE,  
                                    Yield, HMCID, LOScore,
                                    gpsy, gpsm, gpsd, gpsh, gpsmi, gpss
                    FROM   wds_full_processed_output
                    WHERE  serialnumber IN ('1Z0S690TEEM093845','1Z0S690TCEM093832')
                    ",  believeNRows = FALSE)

# select 4 Premier combines
#allData <- sqlQuery(conn, "SELECT *
#                           FROM   wds_full_processed_output
#                           WHERE  serialnumber = '1H0S680SJD0765799' OR
#                                  serialnumber = '1H0S680SAD0765810' OR
#                                  serialnumber = '1H0S680SKD0765767' OR
#                                  serialnumber = '1H0S680SHD0755913'", believeNRows = FALSE)

# create a working copy, so don't need to keep rereading from database
fileData <- allData # select whenever need to restart with original data
dim(fileData) # 987706 (was 1973453)
#fileData <- subset(allData, serialnumber == '1Z0S690TCEM093832') # for "3 - Machine Sum"
#fileData <- subset(allData, field == 'Schaftrift') # for "4 - Field Summary"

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

# select crop family when needed to check results by crop
#fileData <- subset(fileData, crop == "Canola")

# Create additional variables
fileData$inHarvest <- with(fileData, ifelse(ms == 4 | ms == 5, 1, 0)) # ms 4 or 5
fileData$inFldTrav <- with(fileData, ifelse(ms == 4 | ms == 5 | ms == 6, 1, 0)) # ms 4 or 5 or 6
fileData$lossData  <- with(fileData, csl + csp)
fileData$hw        <- with(fileData, ifelse(hwu > hwi, hwi, hwu)) # Header Width value to use for ha

# Rate Power "look up table"
fileData$model <- with(fileData, substr(serialnumber, 4, 7))
fileData$Power <- rep(0, length(fileData$model))
fileData$Power[fileData$model == "S670"] <- 292
fileData$Power[fileData$model == "S680"] <- 353
fileData$Power[fileData$model == "S690"] <- 405

# counts for Logistics metrics
(N  <- with(fileData, length(ms))) 
(N1 <- with(fileData, length(ms[ms == 1])))
(N2 <- with(fileData, length(ms[ms == 2])))
(N3 <- with(fileData, length(ms[ms == 3])))
(N4 <- with(fileData, length(ms[ms == 4])))
(N5 <- with(fileData, length(ms[ms == 5])))
(N7 <- with(fileData, length(ms[ms == 7])))

# Sep Hours + Harvesting Performance Scores (averages in ms 4 or 5):
# 1. OPScore
# 2. GPScore
# 3. PUScore
# 4. FEScore
# 5. GLScore

SHE     <- sum(fileData$se == 1, na.rm = TRUE)/sph
OPScore <- with(fileData, mean(opscore[inHarvest == 1], na.rm = TRUE))
GPScore <- with(fileData, mean(gpscore[inHarvest == 1], na.rm = TRUE))
PUScore <- with(fileData, mean(puscore[inHarvest == 1], na.rm = TRUE))
FEScore <- with(fileData, mean(fescore[inHarvest == 1], na.rm = TRUE))
GLScore <- with(fileData, mean(glscore[inHarvest == 1], na.rm = TRUE))

cbind(SHE, OPScore, GPScore, PUScore, FEScore, GLScore)
data.frame(SHE     = round(SHE    , 1), 
           OPScore = round(OPScore, 0), 
           GPScore = round(GPScore, 0), 
           PUScore = round(PUScore, 0), 
           FEScore = round(FEScore, 0), 
           GLScore = round(GLScore, 0))


# Harvesting Performance - Engineering Units
# 1. Harvest Performance Pillars - Grain Prod [t/h]
#    = avg(PRO) in ms 4 or 5
# 2. Harvest Performance Pillars - Power Util [%] 
#    Rated Power for Model from Look Up Table (e.g. 405 kW for S690 - Qft)
#    = 100 * avg(EP)/(Rated Power) in ms 4 or 5 
# 3. Harvest Performance Pillars - Fuel Econ [I/t]
#    = avg(FCIH)
# 4. Harvest Performance Pillars - Total Loss [Strikes/s] 
#    = avg(CSL + CSP) in ms 4 or 5
# 5. Grain Loss - Sep loss [Strikes/s]
#    = avg(ASLH) in ms 4 or 5
# 6. Grain Loss - LH shoe loss [Strikes/s]
#    = avg(ASLLH) in ms 4 or 5
# 7. Grain Loss - RH shoe loss [Strikes/s]
#    = avg(ASLRH) in ms 4 or 5

pro   <- with(fileData, mean(pro[inHarvest == 1], na.rm = TRUE))
pu    <- 100*with(fileData, mean(ep[inHarvest == 1]/Power[inHarvest == 1], na.rm = TRUE))
fcih  <- with(fileData, mean(fcih[inHarvest == 1], na.rm = TRUE))
loss  <- with(fileData, mean(lossData[inHarvest == 1], na.rm = TRUE))
aslh  <- with(fileData, mean(aslh[inHarvest == 1], na.rm = TRUE))
asllh <- with(fileData, mean(asllh[inHarvest == 1], na.rm = TRUE))
aslrh <- with(fileData, mean(aslrh[inHarvest == 1], na.rm = TRUE))

cbind(pro, pu, fcih, loss, aslh, asllh, aslrh)
data.frame(pro   = round(pro  , 0), 
           pu    = round(pu   , 0), 
           fcih  = round(fcih , 1), 
           loss  = round(loss , 0), 
           aslh  = round(aslh , 0), 
           asllh = round(asllh, 0), 
           aslrh = round(aslrh, 0)) 

# Power Summary
# 1. Engine - Harvesting [kW]
#    = avg(EP) in ms 5
# 2. Engine - Harv & UL [kW]
#    = avg(EP) in ms 4 or 5
# 3. Avg Harv Specific Pwr [kW/t/h] 
#    = avg(EP/PRO) in ms 4 or 5
# 4. Propulsion Power [kW] 
#    = avg(PP) in ms 4 or 5

ep5  <- with(fileData, mean(ep[ms == 5], na.rm = TRUE))
ep45 <- with(fileData, mean(ep[inHarvest == 1], na.rm = TRUE))
ahsp <- with(fileData, mean(ifelse(pro[inHarvest == 1] == 0, NA, ep[inHarvest == 1]/pro[inHarvest == 1]), na.rm = TRUE))
pp   <- with(fileData, mean(pp[inHarvest == 1], na.rm = TRUE))

cbind(ep5, ep45, ahsp, pp)
data.frame(ep5  = round(ep5 , 0), 
           ep45 = round(ep45, 0), 
           ahsp = round(ahsp, 1), 
           pp   = round(pp  , 0))

# Combine Logisistics
# 1. Overall Logistics Score [%] - ms = all
# 2. HLT/Harvest Ratio %
# 3. Unload Ratio %
# 4. Productive Ratio %
# 5. Idle Ratio %
# 6. Idle waiting to unload %
# 7. Field Transport %

LOScore <- with(fileData, mean(loscore, na.rm = TRUE))
hlth    <- 100*with(fileData, sum(gpssp[inHarvest == 1]/scf, na.rm = TRUE)/sum(gpssp[inFldTrav == 1]/scf, na.rm = TRUE))
ulr     <- 100*(N4/(N3 + N4))
pr      <- 100*((N4 + N5)/N)
ir      <- 100*((N1 + N2)/N)
irw     <- 100*(N2/N)
ft      <- 100*(N7/N)

cbind(LOScore, hlth, ulr, pr, ir, irw, ft)

data.frame(LOScore = round(LOScore, 0), 
           hlth    = round(hlth   , 0), 
           ulr     = round(ulr    , 0), 
           pr      = round(pr     , 0), 
           ir      = round(ir     , 0), 
           irw     = round(irw    , 0), 
           ft      = round(ft     , 0))

# Agronomic & Output Summary    		
# 1. Harvest Avg speed (km/hr)
#    = avg(GPSSP) in ms 4 or 5
# 2. Summed Harv Area (ha) - in ms 4 or 5
# 3. Avg Yield (t/ha)
#    = avg(Yield) in all ms (should be only 4 or 5? SB: YES)
# 4. Avg Moisture (%)
#    = avg(CM) in all ms (should be only 4 or 5? SB: YES)
# 5. Topology - Pitch (Abs deg)
#    = avg(abs(PL0)) in all ms
# 6. Topology - Roll (Abs deg)
#    = avg(abs(RL0)) in all ms

speed <- with(fileData, mean(gpssp[inHarvest == 1], na.rm = TRUE))
area  <- with(fileData, sum(gpssp[inHarvest == 1]*hw[inHarvest == 1]/hcf, na.rm = TRUE))
yield <- with(fileData, mean(yield[inHarvest == 1], na.rm = TRUE))
cm    <- with(fileData, mean(cm[inHarvest == 1], na.rm = TRUE))
pitch <- with(fileData, mean(abs(pl0), na.rm = TRUE))
roll  <- with(fileData, mean(abs(rl0), na.rm = TRUE))

cbind(speed, area, yield, cm, pitch, roll)
data.frame(speed = round(speed, 1), 
           area  = round(area , 0), 
           yield = round(yield, 1), 
           cm    = round(cm,    1), 
           pitch = round(pitch, 1), 
           roll  = round(roll,  1))