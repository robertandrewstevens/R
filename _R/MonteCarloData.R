# Request from Vonda Johnson, 3/12/13
# What is the percent variation contribution of dimention 67, 68 & 70 to the output?
# What is the sensativity of the inputs?   

MCData <- read.table("monte carlo data.txt", header=T, sep=",", as.is=T)
str(MCData)
names(MCData) <- c("Angle", "Dim67", "Dim68", "Dim70")
str(MCData)
head(MCData)
MCData[1,1]
options(digits=10)
MCData[1,1]

pairs(MCData)
options(digits=2)
cor(MCData)
cor(MCData)^2
summary(lm(Angle ~ Dim68, data=MCData), cor=F)