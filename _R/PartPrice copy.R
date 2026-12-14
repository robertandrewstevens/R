library(ggplot2)

setwd("C:\\Users\\rs62172\\Documents\\PartPrice\\")

filedata <- read.csv("CaseIHFann07022013 Andy - Deere ST parts.csv", header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

#  1. MKT_PROD_ID
#  2. MKT_PROD_DSC
#  3. PROD_TERM_CD
#  4. PROD_STATUS_CD
#  5. SHIPPING_WGT
#  6. US_ACTNG_UNIT_CD
#  7. US_NET_PRICE_AMT
#  8. US_LIST_PRICE_AMT
#  9. US_NET_EXCH_AMT
# 10. US_LIST_EXCH_AMT
# 11. US_PRCNG_SPCL_CD
# 12. Family
# 13. DIVISION
# 14. US_PRCNG_GROUP_ID
# 15. US_VOL_TFWC_AMT
# 16. US_MTRL_COST_AMT
# 17. Demand

length(unique(filedata$MKT_PROD_ID)) # 143195 (all unique)
length(unique(filedata$MKT_PROD_DSC)) # 77472
length(unique(filedata$PROD_TERM_CD)) # 806
length(unique(filedata$PROD_STATUS_CD)) # 5
table(filedata$PROD_STATUS_CD)

summary(filedata$SHIPPING_WGT)
qplot(SHIPPING_WGT, data=filedata[filedata$SHIPPING_WGT < 40,], geom="Histogram", binwidth=1)

length(unique(filedata$US_ACTNG_UNIT_CD)) # 63

summary(filedata$US_NET_PRICE_AMT)
qplot(US_NET_PRICE_AMT, data=filedata[filedata$US_NET_PRICE_AMT < 350,], geom="Histogram", binwidth=1)

summary(filedata$US_LIST_PRICE_AMT)
sum(filedata$US_NET_PRICE_AMT - filedata$US_LIST_PRICE_AMT)
plot(filedata$US_LIST_PRICE_AMT - filedata$US_NET_PRICE_AMT)
qplot(US_NET_PRICE_AMT, US_LIST_PRICE_AMT, data=filedata)
qplot(US_LIST_PRICE_AMT, data=filedata[filedata$US_LIST_PRICE_AMT < 350,], geom="Histogram", binwidth=1)

length(unique(filedata$US_NET_EXCH_AMT)) # 1
length(unique(filedata$US_LIST_EXCH_AMT)) # 1
length(unique(filedata$US_PRCNG_SPCL_CD)) # 1420
length(unique(filedata$Family)) # 73

length(unique(filedata$DIVISION)) # 7
table(filedata$DIVISION)

length(unique(filedata$US_PRCNG_GROUP_ID)) # 17
table(filedata$US_PRCNG_GROUP_ID)

summary(filedata$US_VOL_TFWC_AMT)
qplot(US_MTRL_COST_AMT, data=filedata[filedata$US_MTRL_COST_AMT < 50,], geom="Histogram", binwidth=1)

length(unique(filedata$Demand)) # 1
