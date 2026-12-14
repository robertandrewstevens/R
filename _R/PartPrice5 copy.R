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
#  8. Count (H)

Deere2 <- Deere[, c("MKT_PROD_ID", "Family", "US_LIST_PRICE_AMT", "SHIPPING_WGT", "US_PRCNG_SPCL_CD")]
names(Deere2) <- c("Part", "Family", "Price", "Weight", "SPCL_CD")
str(Deere2)

Deere2 <- within(Deere2, {
                          PriceLB <- ifelse(Weight > 0, Price/Weight, NA)
                          STCY <- substr(SPCL_CD, 5, 5)
                          })

str(Deere2)

DeereToMerge <- within(Deere, {
  Part <- MKT_PROD_ID
  Family <- Family
  Price <- US_LIST_PRICE_AMT
  Weight <- SHIPPING_WGT
  STCY <- substr(US_PRCNG_SPCL_CD, 5, 5)
  Source <- "Deere"
})

str(DeereToMerge)

# Start with tab "Deere Hyd. Cylinders"

# Table 1

Deere2Subset <- subset(Deere2, 
                       (Family == "Cylinders") &
                       (10 < Weight & Weight < 400) &
                       (STCY == "1" | STCY == "2" | STCY == "3"))
Table1 <- table(cut(Deere2Subset$PriceLB, breaks = seq(0, 180, 2)))
cbind(Table1)
sum(Table1) # 662 - matches

# Plot 1

Deere2Subset <- subset(Deere2, 
                       (Family == "Cylinders") &
                       (10 < Weight & Weight < 386) &
                       (6 < PriceLB & PriceLB < 37.99) &
                       (STCY == "1" | STCY == "2" | STCY == "3"))
length((Deere2Subset$Family)) # 599 - matches
qplot(Weight, Price, data = Deere2Subset, geom = c("point", "smooth"))
cor(log(Deere2Subset$Weight), log(Deere2Subset$Price))^2 # 0.7664 - matches

# Plot 2

Deere2Subset <- subset(Deere2, 
                       (Family == "Cylinders") &
                       (0 < Weight) &
                       (STCY == "1" | STCY == "2" | STCY == "3"))
length((Deere2Subset$Family)) # 750 - matches
qplot(Weight, Price, data = Deere2Subset, geom = c("point", "smooth"))
cor(log(Deere2Subset$Weight), log(Deere2Subset$Price))^2 # 0.75 - matches

# Table 2

Table2 <- table(cut(Deere2Subset$Weight, breaks=seq(0, 400, 10)))
cbind(Table2)
sum(Table2) # 746, not 750
length(Deere2Subset$Weight[Deere2Subset$Weight >= 400]) # 4 values greater than 400
max(Deere2Subset$Weight) # 472.4

Table2 <- table(cut(Deere2Subset$Weight, breaks=seq(0, 480, 10))) # expand the range to 480
cbind(Table2)
sum(Table2) # 750


# Redo tab

Deere2Subset <- subset(Deere2, 
                       (Family == "Cylinders") &
                       (Weight < 500) &
                       (STCY == "1" | STCY == "2" | STCY == "3"))
Total <- length((Deere2Subset$Family))
Total # 813 - matches

RedoTable1 <- table(cut(Deere2Subset$Price, breaks=seq(0, 2600, 100)))
cbind(RedoTable1)
sum(RedoTable1) # 810, not 813 (3 left off of table)
max(Deere2Subset$Price) # 3492

RedoTable1 <- table(cut(Deere2Subset$Price, breaks=seq(0, 3600, 100))) # expand the range to 3600
cbind(RedoTable1)
sum(RedoTable1) # 813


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


