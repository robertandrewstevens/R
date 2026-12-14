# title:  Idle Data - Timmons
# author: Robert A. Stevens"
# date:   04/27/2017
# output: csv file

# load libraries/packages
library(RODBC)      # Connect to hive tables?

conn <- odbcConnect("HWX")

# To identify variable names
availData <- sqlQuery(conn, "describe dhvha01.session_epoch_log", believeNRows = FALSE)
availData$col_name

# 1H0S680SLF0776570 Timmons #1
# 1H0S680SPF0776575 Timmons #2

den <- sqlQuery(conn, 
                    "SELECT   field, COUNT(field) AS total
                     FROM     dhvha01.session_epoch_log
                     WHERE    serialnumber IN ('1H0S680SLF0776570', '1H0S680SPF0776575')
                     GROUP BY field", 
                    believeNRows = FALSE)

num <- sqlQuery(conn, 
                    "SELECT   field, COUNT(field) AS ms1
                     FROM     dhvha01.session_epoch_log
                     WHERE    serialnumber IN ('1H0S680SLF0776570', '1H0S680SPF0776575') AND ms = 1
                     GROUP BY field", 
                    believeNRows = FALSE)

df <- merge(num, den, by = "field")
df$Idle <- with(df, ms1/total)


write.csv(df, "Timmons-Idle.csv", row.names = TRUE)
