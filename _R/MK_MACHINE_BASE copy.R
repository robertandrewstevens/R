setwd("C:\\Users\\rs62172\\Documents\\")
filename <- "query_20130904_140902v2.csv"
columns <- c("MACH_ID", "PROD_ID", "MKT_MDL_KEY", "PIN", "PIN_NUM_17",
             "NATIVE_PIN", "MKT_MDL", "BMC", "DMC", "MFG_DT", "CATEGORY_CD",
             "CATEGORY_DSC", "SUB_CATEGORY_CD", "SUB_CATEGORY_DSC",
             "JDLINK_RGSTN_TS", "CUR_SBSCR_LVL_DSC", "CUR_LCNSE_LVL_NM",
             "JDLINK_IS_ACTV", "CUR_DVC_NUM", "CUR_DVC_TYP_ID", "CUR_DVC_TYP_DSC",
             "ETL_CREATED_TS", "ETL_CREATED_BY_LOGINID", "ETL_UPDATED_TS",
             "ETL_UPDATED_BY_LOGINID")
length(columns)

filedata <- read.table(file = filename, 
                       header = TRUE, 
                       sep=',',
                       check.names=FALSE,
                       stringsAsFactors=FALSE,
                       fill = TRUE,
                       col.names=columns)

filedata <- read.table(file = filename, 
                       header = TRUE, 
                       sep=',',
                       comment.char = "",
                       nrows = 169251
                       )

filedata <- read.table(file = filename, 
                       header = TRUE, 
                       sep=",",
                       comment.char = ""
                       )

dim(filedata)
names(filedata)
table(filedata$MKT_MDL) # ugly
filedata$PIN7 <- substr(filedata$PIN, 1, 7)
length(unique(filedata$PIN7))
length(filedata$PIN7[filedata$PIN7=="T00764X"])
length(filedata$PIN7[filedata$PIN7!="T00764X"])
length(filedata$PIN7)
dim(filedata)

# never could get the entire file to read, even after replacing "" with NA!
# use SQL to only write HSD records:  WHERE PIN LIKE 'T00764%'

filename <- "query_20130904_151324.csv"
filedata <- read.table(file = filename, 
                       header = TRUE, 
                       sep=",",
                       comment.char = ""
                       )
dim(filedata)
names(filedata)
length(filedata$PROD_ID)
length(unique(filedata$PROD_ID))

min(filedata$PROD_ID) # 38207597
max(filedata$PROD_ID) # 56931189

length(unique(filedata$JDLINK_RGSTN_TS)) # 104
min(filedata$JDLINK_RGSTN_TS[filedata$JDLINK_RGSTN_TS != ""]) # 2009-09-17 12:21:00.000000
max(filedata$JDLINK_RGSTN_TS) # 2013-08-05 13:37:05.000000

length(unique(filedata$ETL_CREATED_TS)) # 4
length(unique(filedata$ETL_CREATED_BY_LOGINID)) # 1
length(unique(filedata$ETL_UPDATED_TS)) # 1
length(unique(filedata$ETL_UPDATED_BY_LOGINID)) # 1