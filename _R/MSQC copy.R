# MSQC.pdf

library(MSQC)


# mult.chart: Multivariate Control Chart
data(dowel1)
mult.chart(dowel1, type = "chi", alpha = 0.05)

#Phase I
data(carbon1)
mult.chart(type = "t2", carbon1)

#Phase II
Xmv <- mult.chart(carbon1, type = "t2")$Xmv
S <- mult.chart(carbon1, type = "t2")$covariance
colm <- nrow(carbon1)

data(carbon2)
mult.chart(carbon2, type = "t2", Xmv = Xmv, S = S, colm = colm)

# (MEWMA) in Phase II
Xmv <- mult.chart(carbon1, type = "t2")$Xmv
S <- mult.chart(carbon1, type = "t2")$covariance
mult.chart(type = "mewma", carbon2, Xmv = Xmv, S = S)

#Multivariate Cumulative Sum (MCUSUM) in Phase I
mult.chart(type = "mcusum", carbon2)
mult.chart(type = "mcusum2", carbon2)


av <- read.csv("Ag_Variation_Report.csv", header = TRUE)
str(av)


# mult.chart: Multivariate Control Chart
mult.chart(av[ , 8:10], type = "chi", alpha = 0.05)

#Phase I
mult.chart(type = "t2", av[ , 8:10])

#Phase II
Xmv <- mult.chart(av[ , 8:10], type = "t2")$Xmv
S <- mult.chart(av[ , 8:10], type = "t2")$covariance
colm <- nrow(av[ , 8:10])

mult.chart(av[ , 8:10], type = "t2", Xmv = Xmv, S = S, colm = colm)

# (MEWMA) in Phase II
Xmv <- mult.chart(av[ , 8:10], type = "t2")$Xmv
S <- mult.chart(av[ , 8:10], type = "t2")$covariance
mult.chart(type = "mewma", av[ , 8:10], Xmv = Xmv, S = S)

#Multivariate Cumulative Sum (MCUSUM) in Phase I
mult.chart(type = "mcusum", av[ , 8:10])
mult.chart(type = "mcusum2", av[ , 8:10])


library(car)

par(pty = "s")
scatterplotMatrix(av[ , 8:10])

par(pty = "m")
scatterplotMatrix(av[ , 8:10])

pairs(av[ , 8:10], col = av$crop)

library(ggplot2)
library(GGally)
ggpairs(iris, aes(colour = Species, alpha = 0.4))

table(av$crop)

av2 <- av[c(5, 8:10)]
av2 <- subset(av2, crop %in% c("Canola", "Corn", "Soybeans", "Wheat"))
ggpairs(av2, aes(colour = crop, alpha = 0.25))
