library(ggplot2)

setwd("C:\\Users\\rs62172\\Documents\\PartPrice\\")

filedata <- read.csv("CaseIHFann07022013 Andy - DeereHydCylR.csv", header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

#  1. MKT_PROD_ID
#  2. MKT_PROD_DSC
#  3. PROD_TERM_CD
#  4. PROD_STATUS_CD
#  5. SHIPPING_WGT
#  6. US_ACTNG_UNIT_CD
#  7. US_NET_PRICE_AMT
#  8. USAdjustedList
#  9. DeerePriceLB
# 10. US_LIST_PRICE_AMT
# 11. US_PRCNG_SPCL_CD
# 12. Family
# 13. DIVISION
# 14. US_PRCNG_GROUP_ID
# 15. US_VOL_TFWC_AMT
# 16. US_MTRL_COST_AMT
# 17. Demand

length(unique(filedata$MKT_PROD_ID)) # 813 (all unique)
length(unique(filedata$MKT_PROD_DSC)) # 633
length(unique(filedata$PROD_TERM_CD)) # 7
table(filedata$PROD_TERM_CD)
length(unique(filedata$PROD_STATUS_CD)) # 3
table(filedata$PROD_STATUS_CD)

summary(filedata$SHIPPING_WGT)
qplot(SHIPPING_WGT, data=filedata[filedata$SHIPPING_WGT < 200,], geom="Histogram", binwidth=1)

length(unique(filedata$US_ACTNG_UNIT_CD)) # 19

summary(filedata$US_NET_PRICE_AMT)
qplot(US_NET_PRICE_AMT, data=filedata[filedata$US_NET_PRICE_AMT < 2000,], geom="Histogram", binwidth=10)

summary(filedata$US_LIST_PRICE_AMT)
plot(filedata$US_LIST_PRICE_AMT - filedata$US_NET_PRICE_AMT)
qplot(US_LIST_PRICE_AMT, US_NET_PRICE_AMT, data=filedata)
qplot(US_LIST_PRICE_AMT, data=filedata[filedata$US_LIST_PRICE_AMT < 2000,], geom="Histogram", binwidth=10)

length(unique(filedata$USAdjustedList)) # 441
summary(filedata$USAdjustedList)
qplot(USAdjustedList, data=filedata[filedata$USAdjustedList < 2000,], geom="Histogram", binwidth=10)

length(unique(filedata$DeerePriceLB)) # 740
summary(filedata$DeerePriceLB)
qplot(DeerePriceLB, data=filedata[filedata$DeerePriceLB < 100,], geom="Histogram", binwidth=1)

length(unique(filedata$US_PRCNG_SPCL_CD)) # 3
table(filedata$US_PRCNG_SPCL_CD)

length(unique(filedata$Family)) # 1
table(filedata$Family)

length(unique(filedata$DIVISION)) # 3
table(filedata$DIVISION)

length(unique(filedata$US_PRCNG_GROUP_ID)) # 4
table(filedata$US_PRCNG_GROUP_ID)

length(unique(filedata$US_VOL_TFWC_AMT)) # 716
summary(filedata$US_VOL_TFWC_AMT)
qplot(US_MTRL_COST_AMT, data=filedata[filedata$US_MTRL_COST_AMT < 1000,], geom="Histogram", binwidth=10)

length(unique(filedata$Demand)) # 143
summary(filedata$Demand)
qplot(Demand, data=filedata[filedata$Demand < 100,], geom="Histogram", binwidth=1)
