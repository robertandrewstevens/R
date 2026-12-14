# Milan PDC Part Pricing Data Analysis
# Robert A. Stevens, 11/19/13

library(ggplot2)

setwd("C:\\Users\\rs62172\\Documents\\PartPrice\\")

Deere <- read.csv("CaseIHFann07022013 Andy - Deere ST parts.csv", header=TRUE, as.is = TRUE)
Case  <- read.csv("CaseIHFann07022013 Andy - CaseIHFann.csv"    , header=TRUE, as.is = TRUE)

str(Deere)
names(Deere)
#  1. MKT_PROD_ID (A)
#  2. MKT_PROD_DSC (B)
#  3. PROD_TERM_CD (C)
#  4. PROD_STATUS_CD (D)
#  5. SHIPPING_WGT (E)
#  6. US_ACTNG_UNIT_CD (F)
#  7. US_NET_PRICE_AMT (G)
#  8. US_LIST_PRICE_AMT (H)
#  9. US_NET_EXCH_AMT (I)
# 10. US_LIST_EXCH_AMT (J)
# 11. US_PRCNG_SPCL_CD (K)
# 12. Family (L)
# 13. DIVISION (M)
# 14. US_PRCNG_GROUP_ID (N)
# 15. US_VOL_TFWC_AMT (O)
# 16. US_MTRL_COST_AMT (P)
# 17. Demand (Q)

str(Case)
names(Case)
#  1. PartNumber (A)
#  2. Description (B)
#  3. ListPrice (C)
#  4. NetPrice (D)
#  5. YN (E)
#  6. Weight (F)
#  7. Date (G)
#  8. Count

# Start with tab "Deere Hyd. Cylinders"

summary(filedata$SHIPPING_WGT)
qplot(SHIPPING_WGT, data=filedata[filedata$SHIPPING_WGT < 40,], geom="Histogram", binwidth=1)

Cylinders <- subset(filedata, Family == "Cylinders")
length(Cylinders$Family) # 1762 (same as tab "Deere Hyd. Cylinders")

summary(Cylinders$SHIPPING_WGT)
qplot(SHIPPING_WGT, data=Cylinders[Cylinders$SHIPPING_WGT < 40,], geom="Histogram", binwidth=1)

length(filedata$SHIPPING_WGT)
length(Cylinders$SHIPPING_WGT)

sum(!is.na(filedata$SHIPPING_WGT))
sum(!is.na(Cylinders$SHIPPING_WGT))

length(na.omit(filedata$SHIPPING_WGT))
length(na.omit(Cylinders$SHIPPING_WGT))

length(filedata$SHIPPING_WGT[filedata$SHIPPING_WGT==0])
length(Cylinders$SHIPPING_WGT[Cylinders$SHIPPING_WGT==0])

head(Cylinders)

summary(Cylinders$SHIPPING_WGT)
length(Cylinders$SHIPPING_WGT)
length(Cylinders$SHIPPING_WGT[Cylinders$SHIPPING_WGT==0])
length(is.na(Cylinders$SHIPPING_WGT))

Cylinders <- within(Cylinders, {
                    DeerePriceLB <- ifelse(SHIPPING_WGT > 0, 
                                           US_LIST_PRICE_AMT/SHIPPING_WGT, 
                                           NA)})

length(Cylinders$DeerePriceLB)
length(na.omit(Cylinders$DeerePriceLB))
length(Cylinders$DeerePriceLB) - length(na.omit(Cylinders$DeerePriceLB))

summary(Cylinders$DeerePriceLB)


table(cut(Cylinders$DeerePriceLB, breaks=seq(0, 182, 2)))
cbind(table(cut(Cylinders$DeerePriceLB, breaks=seq(0, 182, 2))))
sum(table(cut(Cylinders$DeerePriceLB, breaks=seq(0, 182, 2)))) # 1647

CylindersBin <- subset(Cylinders, 10 < SHIPPING_WGT & SHIPPING_WGT < 400)

min(CylindersBin$SHIPPING_WGT)
max(CylindersBin$SHIPPING_WGT)

cbind(table(cut(CylindersBin$DeerePriceLB, breaks=seq(0, 180, 2))))
sum(table(cut(CylindersBin$DeerePriceLB, breaks=seq(0, 180, 2)))) # 1291 (not 662)

CylindersBin$STCY <- substr(CylindersBin$US_PRCNG_SPCL_CD, 5, 5)
CylindersBin2 <- subset(CylindersBin, STCY == "1" | STCY == "2" | STCY == "3")

cbind(table(cut(CylindersBin2$DeerePriceLB, breaks=seq(0, 180, 2))))
sum(table(cut(CylindersBin2$DeerePriceLB, breaks=seq(0, 180, 2)))) # 662 !!!

CylindersSub1 <- subset(Cylinders, 10 < SHIPPING_WGT & SHIPPING_WGT < 386)
CylindersSub2 <- subset(CylindersSub1, 6 < DeerePriceLB & DeerePriceLB < 37.99)
CylindersSub3 <- subset(CylindersSub2, DIVISION == "AG")
length((CylindersSub3$Family)) # 1031, not 599
CylindersSub3$STCY <- substr(CylindersSub3$US_PRCNG_SPCL_CD, 5, 5)
CylindersSub4 <- subset(CylindersSub3, STCY == "1" | STCY == "2" | STCY == "3")
length((CylindersSub4$Family)) # 596, not 599

CylindersSub1 <- subset(Cylinders, 10 < SHIPPING_WGT & SHIPPING_WGT < 386)
CylindersSub2 <- subset(CylindersSub1, 6 < DeerePriceLB & DeerePriceLB < 37.99)
length((CylindersSub2$Family)) # 1031, not 599
CylindersSub2$STCY <- substr(CylindersSub2$US_PRCNG_SPCL_CD, 5, 5)
CylindersSub3 <- subset(CylindersSub2, STCY == "1" | STCY == "2" | STCY == "3")
length((CylindersSub3$Family)) # 599!!!

plot(CylindersSub3$SHIPPING_WGT, CylindersSub3$US_LIST_PRICE_AMT)
cor(log(CylindersSub3$SHIPPING_WGT), log(CylindersSub3$US_LIST_PRICE_AMT))^2

CylindersPlot2 <- subset(Cylinders, SHIPPING_WGT > 0)
CylindersPlot2$STCY <- substr(CylindersPlot2$US_PRCNG_SPCL_CD, 5, 5)
CylindersPlot2 <- subset(CylindersPlot2, STCY == "1" | STCY == "2" | STCY == "3")
length((CylindersPlot2$Family)) # 750!!!

plot(CylindersPlot2$SHIPPING_WGT, CylindersPlot2$US_LIST_PRICE_AMT)
cor(log(CylindersPlot2$SHIPPING_WGT), log(CylindersPlot2$US_LIST_PRICE_AMT))^2

table(cut(CylindersPlot2$SHIPPING_WGT, breaks=seq(0, 400, 10)))
cbind(table(cut(CylindersPlot2$SHIPPING_WGT, breaks=seq(0, 400, 10))))
sum(table(cut(CylindersPlot2$SHIPPING_WGT, breaks=seq(0, 400, 10)))) # 746, not 750
length(CylindersPlot2$SHIPPING_WGT[CylindersPlot2$SHIPPING_WGT >= 400]) # 4
max(CylindersPlot2$SHIPPING_WGT) # 472.4


# Redo tab

CylRedoTable1 <- subset(Cylinders, SHIPPING_WGT < 500)
CylRedoTable1$STCY <- substr(CylRedoTable1$US_PRCNG_SPCL_CD, 5, 5)
CylRedoTable1 <- subset(CylRedoTable1, STCY == "1" | STCY == "2" | STCY == "3")
Total <- length((CylRedoTable1$Family))
Total # 813 - matches!

RedoTable1 <- table(cut(CylRedoTable1$US_LIST_PRICE_AMT, breaks=seq(0, 2600, 100)))
cbind(RedoTable1)
sum(RedoTable1) # 810, not 813 (3 left off of table)

Percent <- 100*round(RedoTable1/Total, 2)
cbind(RedoTable1, Percent)

RedoPlot1 <- data.frame(RedoTable1, RedoTable1/Total)
str(RedoPlot1)
names(RedoPlot1) <- c("PriceBin1", "Count", "PriceBin2", "Percent")
RedoPlot1$Price <- seq(100, 2600, by=100)
str(RedoPlot1)
qplot(Price, Percent, data = RedoPlot1, geom = c("point", "line"))

RedoTable2 <- cbind(median(CylRedoTable1$US_LIST_PRICE_AMT), mean(CylRedoTable1$US_LIST_PRICE_AMT))
colnames(RedoTable2) <- c("Median Price ($)", "Mean Price ($)")
row.names(RedoTable2) <- "Deere"
RedoTable2 <- round(RedoTable2, 2)
cbind(RedoTable2)


Demand <- read.csv("US ST Parts Demand 08142013 Results.csv", header=TRUE, as.is = TRUE)
str(Demand)
names(Demand)
DemandReduced <- Demand[, c("MKT_PROD_ID", "FISDMD_R0YR1_QTY")]
str(DemandReduced)

CylRedoMerge <- merge(CylRedoTable1, DemandReduced, 
                      by.x = "MKT_PROD_ID", by.y = "MKT_PROD_ID")
str(CylRedoMerge)

qplot(US_LIST_PRICE_AMT, FISDMD_R0YR1_QTY, data = CylRedoMerge, geom = "point")

CylRedoPlot3 <- subset(CylRedoMerge, FISDMD_R0YR1_QTY > 24)
length((CylRedoPlot3$Family)) # 198 - matches

qplot(SHIPPING_WGT, US_LIST_PRICE_AMT, data = CylRedoPlot3, geom = c("point", "smooth"))


#########

Cylinders500 <- subset(Cylinders, SHIPPING_WGT < 500)
length((Cylinders500$Family)) # 1720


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
