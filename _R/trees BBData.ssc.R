library(MASS)
library(rpart)
set.seed(123)


BBData.rp <- rpart(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6, BBData, cp = 1e-3)
BBData.rp  # gives a large tree
print(BBData.rp, cp = 0.01)

plot(BBData.rp, uniform = T)
text(BBData.rp, digits = 3)

print(BBData.rp, cp = 0.006, digits = 3)
BBData.rp1 <- prune(BBData.rp, cp = 0.006)
plot(BBData.rp1, branch = 0.4, uniform = T)
text(BBData.rp1, digits = 3)

printcp(BBData.rp)

summary(BBData.rp)

plotcp(BBData.rp)
print(BBData.rp, cp=0.32)

BBData.rp2 <- prune(BBData.rp, cp = 0.32)
plot(BBData.rp2, uniform = T)
text(BBData.rp2, use.n = T)
