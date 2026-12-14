library(ggplot2)

setwd("C:\\Users\\rs62172\\Documents\\PartPrice\\")

filedata <- read.csv("CaseIHFann07022013 Andy - CaseIHFann.csv", header=TRUE, as.is = TRUE)

str(filedata)
names(filedata)

# 1. PartNumber
# 2. Description
# 3. ListPrice
# 4. NetPrice
# 5. YN (temporary - don't know)
# 6. Weight (lbs)
# 7. Date
# 8. Count (temporary - don't know)

length(unique(filedata$PartNumber)) # 448118 (all unique)
length(unique(filedata$Description)) # 2623

summary(filedata$ListPrice)
qplot(ListPrice, data=filedata[filedata$ListPrice < 300,], geom="Histogram", binwidth=1)
summary(filedata$NetPrice)
qplot(NetPrice, data=filedata[filedata$NetPrice < 300,], geom="Histogram", binwidth=1)
plot(filedata$ListPrice - filedata$NetPrice)
qplot(ListPrice, NetPrice, data=filedata)

length(unique(filedata$YN)) # 2
table(filedata$YN)

summary(filedata$Weight)
qplot(Weight, data=filedata[filedata$Weight < 10,], geom="Histogram", binwidth=0.25)

length(unique(filedata$Date)) # 1

length(unique(filedata$Count)) # 95
summary(filedata$Count)
qplot(Count, data=filedata[filedata$Count < 30,], geom="Histogram", binwidth=1)
