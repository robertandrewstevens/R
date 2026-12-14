# analyze "SummaryV2.csv"

getwd()

setwd("~/Documents")

SummaryV2 <- read.csv("SummaryV2.csv", header = TRUE)

str(SummaryV2)

summary(SummaryV2)

