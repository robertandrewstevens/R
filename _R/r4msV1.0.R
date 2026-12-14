# r4msV1.0.R
# Robert A. Stevens
# 08/19/15
# Purpose:  Make table of epochs for each Machine State for R4 (don't need R2)

# To Do:
# 1. 


# load libraries/packages
library(RODBC)

# define contstants


conn <- odbcConnect("HWX")

# To indentify variable names
availData <- sqlQuery(conn, "describe db_harvestanalytics.wds_full_processed_output", believeNRows = FALSE)
availData$col_name

# define 5 crop families
#Barley   <- c(2, 43, 44, 45)      
#Canola   <- c(3, 17, 37, 38)			
#Corn	   <- c(4, 41)					
#Soybeans <- c(23)						
#Wheat	   <- c(26, 27, 28, 29, 30, 31, 32)
#Popcorn  <- c(15, 16, 42) # (yellow, white), mainly S680
#Oats     <- c(12, 40) # (Euro, Oats), mainly S680
#Sunflow  <- c(24, 25, 34, 35) # (Oil, E Ind, E Oil), mainly S670
#EdiBeans <- c( 5,  8, 11, 47) # Lentils/Navy Beans/Lupins, mainly S680


# R2 S670 Combines
# 1Z0S670AHDL091485 Lembacher
# 1Z0S670ATEM093074 Agrarprodukte Schmölln #1
# 1Z0S670ACEM093050 Agrarprodukte Schmölln #2

#R2S670 <- sqlQuery(conn, 
#                    "SELECT serialnumber, hmcid, fcih, pro, ms, cds, chs
#                     FROM   wds_full_processed_output
#                     WHERE  serialnumber IN ('1Z0S670AHDL091485', '1Z0S670ATEM093074', '1Z0S670ACEM093050')
#                     AND ms IN (4, 5)", 
#                    believeNRows = FALSE)

#dim(R2S670) # 1,078,668 on 05/13/15
#R2S670$region <- "R2"


# R4 S670 combines
# 1H0S670SJD0765148 Befort #8
# 1H0S670SCD0765161 Befort #14
# 1H0S670SPD0765146 Befort #6
# 1H0S670SVE0765266 Befort #15
# 1H0S670SCE0765601	Befort #16
# 1H0S670SCE0765685	Frederick #8
# 1H0S670SCE0765654	Frederick #5
# 1H0S670SCE0765573	Frederick #10
# 1H0S670SJE0766785	Kieser #2
# 1H0S670SCE0766991	Kieser #3

R4S670 <- sqlQuery(conn, 
                    "SELECT ms
                     FROM   wds_full_processed_output
                     WHERE  serialnumber IN ('1H0S670SJD0765148', '1H0S670SCD0765161', '1H0S670SPD0765146',
                                             '1H0S670SVE0765266', '1H0S670SCE0765601', '1H0S670SCE0765685',	
                                             '1H0S670SCE0765654', '1H0S670SCE0765573', '1H0S670SJE0766785',
                                             '1H0S670SCE0766991')", 
                    believeNRows = FALSE)

dim(R4S670) # 7,005,159 on 5/13/15
R4S670$region <- "R4"

#S670 <- rbind(R2S670, R4S670)
#rm(R2S670)
#rm(R4S670)


# R2 S680 Combines
# 1Z0S680ACEM094018  Gradwohl
# 1H0S680SECO745978  Porst

#R2S680 <- sqlQuery(conn, 
                    "SELECT serialnumber, hmcid, fcih, pro, ms, cds, chs
                     FROM   wds_full_processed_output
                     WHERE  serialnumber IN ('1Z0S680ACEM094018', '1H0S680SECO745978')
                     AND ms IN (4, 5)", 
                    believeNRows = FALSE)

#dim(R2S680)
#R2S680$region <- "R2"

# R4 S680 combines
# 1H0S680SLD0765100 Danielski #8
# 1H0S680SCD0765108 Danielski #10
# 1H0S680STD0765118  Danielski #11
# 1H0S680STD0765216	Stocks #1
# 1H0S680SPD0765217	Stocks #2
# 1H0S680SKE0767018 Kieser #1
# 1H0S680SAD0756492 Mardel #1
# 1H0S680SLD0756493	Mardel #2
# 1H0S680SJD0757198	Mardel #6
# 1H0S680SJD0765799 Premier #1
# 1H0S680SAD0765810	Premier #2
# 1H0S680SKD0765767	Premier #3
# 1H0S680SHD0755913	Premier #4
# 1H0S680SVD0757219	Kramers	#1
# 1H0S680SCC0746310	Kramers	#2
# 1H0S680SVD0755924	Kramers	#3
# 1H0S680SJD0765723	Davis	#1
# 1H0S680SVD0765725	Davis	#2
# 1H0S680SLD0765727	Davis	#3
# 1H0S680SEE0766378	Rosenwinkle	#1
# 1H0S680SPE0766367	Rosenwinkle	#2
# 1H0S680SAE0766389	Rosenwinkle	#3
# 1H0S680SED0756772	Rosenwinkle	#4
# 1H0S680SAE0766747	Ag Navigator #1
# 1H0S680SJE0766646	Ag Navigator #2
# 1H0S680SCE0766650	Ag Navigator #3

R4S680 <- sqlQuery(conn, 
                    "SELECT ms
                    FROM   wds_full_processed_output
                    WHERE  serialnumber IN ('1H0S680SLD0765100', '1H0S680SCD0765108', '1H0S680STD0765118', 
                    '1H0S680STD0765216', '1H0S680SPD0765217', '1H0S680SKE0767018',
                    '1H0S680SAD0756492', '1H0S680SLD0756493', '1H0S680SJD0757198',
                    '1H0S680SJD0765799', '1H0S680SAD0765810', '1H0S680SKD0765767',
                    '1H0S680SHD0755913', '1H0S680SVD0757219', '1H0S680SCC0746310',
                    '1H0S680SVD0755924', '1H0S680SJD0765723', '1H0S680SVD0765725',
                    '1H0S680SLD0765727', '1H0S680SEE0766378', '1H0S680SPE0766367',
                    '1H0S680SAE0766389', '1H0S680SED0756772', '1H0S680SAE0766747',
                    '1H0S680SJE0766646', '1H0S680SCE0766650')", 
                    believeNRows = FALSE)
dim(R4S680)
R4S680$region <- "R4"

#S680 <- rbind(R2S680, R4S680)
#rm(R2S680)
#rm(R4S680)


# R2 S690 Combines
# 1H0S690SCCO745566	LWB Kürbs
# 1Z0S690TKEM093981	Gut Flotow #1
# 1Z0S690TVEM093998	Gut Flotow #2
# 1Z0S690TEEM093845	Agrargenossenschaft Querfurt #1
# 1Z0S690TCEM093832	Agrargenossenschaft Querfurt #2

#R2S690 <- sqlQuery(conn, 
#                    "SELECT serialnumber, hmcid, fcih, pro, ms, cds, chs
#                     FROM   wds_full_processed_output
#                     WHERE  serialnumber IN ('1H0S690SCCO745566', '1Z0S690TKEM093981', '1Z0S690TVEM093998', 
#                                             '1Z0S690TEEM093845', '1Z0S690TCEM093832')
#                     AND ms IN (4, 5)", 
#                    believeNRows = FALSE)

#dim(R2S690)
#R2S690$region <- "R2"

# R4 S690 combines
# 1H0S690SVET765312 Stocks #3
# 1H0S690SLET765314	Stocks #4
# 1H0S690SEE0765298 Nykolaishen #1
# 1H0S690SKE0765291	Nykolaishen #2
# 1H0S690SCE0765304	Nykolaishen #4
# 1H0S690SLE0765346	Nykolaishen #6
# 1H0S690SEE0765365 Bezner #1
# 1H0S690SCE0765343	Bezner #2

R4S690 <- sqlQuery(conn, 
                    "SELECT ms
                     FROM   wds_full_processed_output
                     WHERE  serialnumber IN ('1H0S690SVET765312', '1H0S690SLET765314', '1H0S690SEE0765298',
                                             '1H0S690SKE0765291', '1H0S690SCE0765304', '1H0S690SLE0765346',
                                             '1H0S690SEE0765365', '1H0S690SCE0765343')", 
                    believeNRows = FALSE)
dim(R4S690)
R4S690$region <- "R4"

#S690 <- rbind(R2S690, R4S690)
#rm(R2S690)
#rm(R4S690)

# now merge all data and then make subsets based on Region and CDS

#allData <- rbind(S670, S680, S690)
#rm(S670)
#rm(S680)
#rm(S690)
#dim(allData)

R4Data <- rbind(R4S670, R4S680, R4S690)
rm(R4S670)
rm(R4S680)
rm(R4S690)
dim(R4Data)

tab <- table($4Data$ms)
tab
write.csv(tab, "R4ms.csv", row.names = FALSE)
