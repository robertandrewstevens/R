# ArvinMeritor Black Belt Data

library(rpart)
library(rpart.plot)

getwd()

bbdata <- read.csv("BBData.csv", header = TRUE)
str(bbdata)
head(bbdata)
tail(bbdata)

bbdataX <- cbind(bbdata$Dim1, bbdata$Dim2, bbdata$Dim3, bbdata$Dim4, bbdata$Dim5, bbdata$Dim6)
pairs(bbdataX, labels = names(bbdata)[2:7])

# Scatterplot Matrices from the lattice Package 
library(lattice)
splom(bbdata[2:7], groups = bbdata$Status, main = "Color by Status:  Blue = 0 (Failed), Pink = 1 (Passed)")
#splom(bbdata[2:7], groups = bbdata$Status, data = bbdata, diagonal="density")

max(bbdata$Dim6) # 36.698, Part 67, Status = 0 (failed)

library(ggplot2)
plotmatrix(bbdata[2:7])

library(GGally)

ggpairs(data=bbdata, 
        columns=2:7, 
        title="bbdata",
        colour = "Status")

super.sym <- trellis.par.get("superpose.symbol")
splom(bbdata[2:7], groups = bbdata$Status, data = bbdata,
      panel = panel.superpose, 
      key = list(title="Cylinder Test Status",
               columns=2,
               points=list(pch=super.sym$pch[1:2],
                           col=super.sym$col[1:2]),
               text=list(c("Passed","Failed"))))




set.seed(123)
bbdata.rp <- rpart(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6, data = bbdata, cp = 1e-6)
bbdata.rp
plotcp(bbdata.rp)

bbdata.rpp <- prune(bbdata.rp, cp = 0.026)
bbdata.rpp

plotTitle <- "Recursive Partitioning Results for Status"
prp(bbdata.rpp, type = 2, nn = TRUE, fallen.leaves = TRUE, faclen = 0, varlen = 0, shadow.col = "grey", 
    branch.lty = 3, main = plotTitle)


pairs(cbind(bbdata$Dim1, bbdata$Dim2, bbdata$Dim6), labels=c("Dim1","Dim2","Dim6"))

pairs(cbind(bbdata$Dim1[bbdata$Status==0], bbdata$Dim2[bbdata$Status==0], bbdata$Dim6[bbdata$Status==0]), labels=c("Dim1","Dim2","Dim6"))
pairs(cbind(bbdata$Dim1[bbdata$Status==1], bbdata$Dim2[bbdata$Status==1], bbdata$Dim6[bbdata$Status==1]), labels=c("Dim1","Dim2","Dim6"))

plot(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355])

plot(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], type="n")
text(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], bbdata$Status)
abline(v=3.5696)
abline(h=36.0395)
abline(h=36.0756)

plot(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], type="n")
text(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], bbdata$Status)
abline(v=3.5696, lty=2)
abline(h=36.0395, lty=2)
abline(h=36.0756, lty=2)

summary(glm(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6, data=bbdata, family=binomial))

summary(glm(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6, data=bbdata, family=binomial), corr=F)
 
summary(glm(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6 + Dim2:Dim6, data=bbdata, family=binomial), corr=F)


summary(glm(Status ~ Dim1 + Dim2 + Dim3 + Dim4 + Dim5, data=bbdata, family=binomial), corr=F)

summary(glm(Status ~ (Dim1 + Dim2 + Dim3 + Dim4 + Dim5 + Dim6)^2, data=bbdata, family=binomial), corr=F)

bbdata$SDim1 <- (bbdata$Dim1 - mean(bbdata$Dim1))/sqrt(var(bbdata$Dim1))
bbdata$SDim2 <- (bbdata$Dim2 - mean(bbdata$Dim2))/sqrt(var(bbdata$Dim2))
bbdata$SDim3 <- (bbdata$Dim3 - mean(bbdata$Dim3))/sqrt(var(bbdata$Dim3))
bbdata$SDim4 <- (bbdata$Dim4 - mean(bbdata$Dim4))/sqrt(var(bbdata$Dim4))
bbdata$SDim5 <- (bbdata$Dim5 - mean(bbdata$Dim5))/sqrt(var(bbdata$Dim5))
bbdata$SDim6 <- (bbdata$Dim6 - mean(bbdata$Dim6))/sqrt(var(bbdata$Dim6))

summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6, data=bbdata, family=binomial), corr=F)
                                                                       
summary(glm(Status ~ (SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6)^2, data=bbdata, family=binomial), corr=F)
                                                                       
summary(glm(Status ~ (SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6)^2, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ (SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6)^2 - SDim2, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ (SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6)^2 - SDim2 - SDim3:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6 + SDim1:SDim2 + SDim1:SDim3 + SDim1:SDim4 + SDim1:SDim5 + SDim1:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim6 + SDim1:SDim2 + SDim1:SDim6 + SDim2:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim6 + SDim1:SDim2 + SDim1:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim6 + SDim1:SDim2, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim6 + SDim1:SDim2 -1, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim6 -1, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim6 -1, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim4 + SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim2, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim1:SDim4, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim1:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim1:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim2:SDim3, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim2:SDim4, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim2:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim2:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim1:SDim3 + SDim3:SDim4, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim4:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim4:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim6 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim4 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6 + SDim3:SDim4:SDim5, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6 + SDim3:SDim4:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6 + SDim4:SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       
summary(glm(Status ~ -1 + SDim1 + SDim2 + SDim3 + SDim5 + SDim3:SDim4 + SDim3:SDim6 + SDim5:SDim6, data=bbdata, family=binomial, maxit=30), corr=F)
                                                                       

set.seed(123)
rpart(Status ~ Dim1 + Dim5 + Dim6, data = bbdata)

set.seed(123)
bbdata.rp <- rpart(Status ~ Dim1 + Dim5 + Dim6, data = bbdata, cp = 1e-6)

plotcp(bbdata.rp)

bbdata.rpp <- prune(bbdata.rp, cp = 0.12)

bbdata.rpp

plot(bbdata.rpp)
text(bbdata.rpp)

pairs(cbind(bbdata$Dim1, bbdata$Dim5, bbdata$Dim6), labels=c("Dim1","Dim5","Dim6"))

plot(bbdata$Dim2[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355])

plot(bbdata$Dim5[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355])

plot(bbdata$Dim5[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], type="n")
text(bbdata$Dim5[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], bbdata$Status)
abline(v=1.32515, lty=2)
abline(h=36.0367, lty=2)

plot(bbdata$Dim5[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], type="n")
text(bbdata$Dim5[bbdata$Dim1<40.4355], bbdata$Dim6[bbdata$Dim1<40.4355], bbdata$Status)
abline(h=36.0367, lty=1)
abline(v=1.32515, lty=1)

plot(bbdata$Dim1, bbdata$Dim5, type="n")
text(bbdata$Dim1, bbdata$Dim5, bbdata$Status)
abline(v=40.4355, lty=1)
abline(h=1.32515, lty=1)

14/18
15/18
8/57
17/54
8/54
7/54
6/54
5/54

cbind(bbdata$Dim1, bbdata$Dim5, bbdata$Dim6, bbdata$Status)

cbind(bbdata$Dim1, bbdata$Dim1>40.4355,bbdata$Dim5, bbdata$Dim6, bbdata$Status)

plot(factor(bbdata$Dim1>40.4355), bbdata$Status)

cbind(bbdata$Dim1, bbdata$Dim1>40.4355, bbdata$Dim5, bbdata$Dim5>1.32515, bbdata$Dim6, bbdata$Status)

bbdata$GDim1 <- bbdata$Dim1<40.4355
bbdata$GDim1

bbdata$GDim5 <- bbdata$Dim5<1.32515
bbdata$GDim6 <- bbdata$Dim6<36.0367
bbdata$Group <- rep(4,length(bbdata$GDim1))
bbdata$Group[!bbdata$GDim1] <- 1
bbdata$Group[bbdata$GDim1 && bbdata$GDim5] <-2

bbdata$Group[bbdata$GDim1 & bbdata$GDim5] <- 2
bbdata$Group
bbdata$Group[bbdata$GDim1 & !bbdata$GDim5 & bbdata$GDim6] <- 3
plot(factor(bbdata$Group), bbdata$Status)
