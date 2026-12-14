library(ggplot2)

setwd("C:\\Users\\rs62172\\Documents\\PartPrice\\")

filedata <- read.csv("CaseIHFann07022013 Andy - CaseIHHydCylR.csv", header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

# 1. PartNumber
# 2. Description
# 3. ListPrice
# 4. NetPrice
# 5. YN (temporary - don't know)
# 6. Weight (lbs)
# 7. Date
# 8. PkgQty
# 9. PriceWeight (Price/Weight)

length(unique(filedata$PartNumber)) # 2172 (2176 total so some repeats)
length(unique(filedata$Description)) # 10
table(filedata$Description)

summary(filedata$ListPrice)
qplot(ListPrice, data=filedata[filedata$ListPrice < 10000,], geom="Histogram", binwidth=1)
summary(filedata$NetPrice)
qplot(NetPrice, data=filedata[filedata$NetPrice < 10000,], geom="Histogram", binwidth=1)
plot(filedata$ListPrice - filedata$NetPrice)
qplot(ListPrice, NetPrice, data=filedata)

length(unique(filedata$YN)) # 3
table(filedata$YN)

summary(filedata$Weight)
qplot(Weight, data=filedata[filedata$Weight < 2000,], geom="Histogram", binwidth=1)

length(unique(filedata$Date)) # 2
table(filedata$Date)

length(unique(filedata$PkgQty)) # 2 (some missing values)
table(filedata$PkgQty)

length(unique(filedata$PriceWeight)) # 2017 out of 2176
summary(filedata$PriceWeight)
qplot(PriceWeight, data=filedata[filedata$PriceWeight < 200,], geom="Histogram", binwidth=1)

# where did the 5 missing values come from?  They were not in the bigger dataset
