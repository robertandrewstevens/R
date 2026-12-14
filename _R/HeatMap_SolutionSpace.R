library(pracma)
library(plyr)
library(dplyr)
library(ggplot2)
library(gridExtra)
library(grid)


##Working Directory
setwd("C:\\Users\\pn33031\\Desktop\\KT_Documents\\data")

span <- seq(0.1,1,0.1)
power <- 1:10
solution.space <- expand.grid(span,power)

fit.loess <- function(solution, mean.org, sd.org, testdata)
{
  span <- solution[1]
  power <- solution[2]
  loess_span_power <- loess(pro^power~index, data = testdata, span = span)
  loess_span_power_positive <- ifelse(loess_span_power$fitted < 0 , 0, loess_span_power$fitted)
  root_loess_span_power <- nthroot(loess_span_power_positive,power)
  
  mean_span_power <- mean(root_loess_span_power)
  sd_span_power <- sd(root_loess_span_power)
  
  mean_shift <- ((mean_span_power - mean.org) / mean.org)
  sd_shift <- ((sd_span_power - sd.org) / sd.org)
  
  returnData <- c(span,power,mean.org,mean_span_power,mean_shift,sd.org,sd_span_power,sd_shift)
}

#######################***********20K Dataset***********#####################

testData20<-read.csv("data20k.csv")
testData20k<- subset(testData20,select = c(DateTime,pro))
testData20k$DateTime<- as.POSIXct(testData20k$DateTime)
testData20k<-arrange(testData20k,DateTime)
testData20k$index <- 1:NROW(dplyr::arrange(testData20k,DateTime))

sd.org.20k <- round(sd(testData20k$pro),5)
mean.org.20k <- round(mean(testData20k$pro),5)

solution.space.metrics20k <- t(apply(solution.space, 1, FUN = fit.loess, mean.org.20k, sd.org.20k, testData20k))
solution.space.metrics20k <- as.data.frame(solution.space.metrics20k)
names(solution.space.metrics20k) <- c("Span","Power","Org Mean","Span-Power Mean","Mean Shift","Org Sd","Span-Power Sd","Sd Shift")

sdShift_mean <- round(mean(solution.space.metrics20k$`Sd Shift`),5)
sdShift_min <- round(min(solution.space.metrics20k$`Sd Shift`),5)
sdShift_max <- round(max(solution.space.metrics20k$`Sd Shift`),5)

meanShift_mean <- round(mean(solution.space.metrics20k$`Mean Shift`),5)
meanShift_min <- round(min(solution.space.metrics20k$`Mean Shift`),5)
meanShift_max <- round(max(solution.space.metrics20k$`Mean Shift`),5)

solution.space.metrics20k$meanShift_std <- round((solution.space.metrics20k$`Mean Shift`-meanShift_min)/(meanShift_max-meanShift_min)*100,0)
solution.space.metrics20k$sdShift_std <- round((1-(solution.space.metrics20k$`Sd Shift`-sdShift_min)/(sdShift_max-sdShift_min))*100,0) 

for (i in 1:100) {
if(between(solution.space.metrics20k$meanShift_std[i],50, 65)) 
  { solution.space.metrics20k$meanShift_class[i] <- 1   }
  else if (between(solution.space.metrics20k$meanShift_std[i],30,50) || between(solution.space.metrics20k$meanShift_std[i],65,80))
  { solution.space.metrics20k$meanShift_class[i] <- 0  }
  else #if (between(solution.space.metrics20k$meanShift_std,0,30) || between(solution.space.metrics20k$meanShift_std,80,100))
  { solution.space.metrics20k$meanShift_class[i] <- -1  }
}

for (i in 1:100) {
  if(between(solution.space.metrics20k$sdShift_std[i],55, 63)) 
  { solution.space.metrics20k$sdShift_class[i] <- 1   }
  else if (between(solution.space.metrics20k$sdShift_std[i],43,55) || between(solution.space.metrics20k$meanShift_std[i],63,75))
  { solution.space.metrics20k$sdShift_class[i] <- 0  }
  else 
  { solution.space.metrics20k$sdShift_class[i] <- -1  }
}

for (i in 1:100) {
  if (solution.space.metrics20k$meanShift_class[i] == 1 & solution.space.metrics20k$sdShift_class[i] == 1) {
    solution.space.metrics20k$solutionClass[i] <- 1 }
  else if (solution.space.metrics20k$meanShift_class[i] == 1 & solution.space.metrics20k$sdShift_class[i] == 0) {
      solution.space.metrics20k$solutionClass[i] <- 0 }
    else if (solution.space.metrics20k$sdShift_class[i] == 1) {
        solution.space.metrics20k$solutionClass[i] <- 0 }
      else solution.space.metrics20k$solutionClass[i] <- -1
    }

heatM20k <- subset(solution.space.metrics20k,select = c(Span,Power,solutionClass))
names(heatM20k) <- c("Span","Power","SolCls20K") #Naming Matrix


######## Plotting Heatmap

plot20k <- ggplot(data = heatM20k, aes(x=Power, y=Span, fill=SolCls20K)) + geom_tile(colour = "white")  + scale_x_continuous(breaks = c(1,2,3,4,5,6,7,8,9,10))
plot20k <- plot20k + scale_y_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1)) #trans = "reverse" 
plot20k<- plot20k + scale_fill_gradientn(colours=c("darkred", "yellow","darkgreen"),guide="colorbar")
plot20k <- plot20k + ggtitle("Plot for 20K Dataset")
plot20k


#######################***********10K Dataset***********#####################

testData10<-read.csv("data10k.csv")
testData10k<- subset(testData10,select = c(DateTime,pro))
testData10k$DateTime<- as.POSIXct(testData10k$DateTime)
testData10k<-arrange(testData10k,DateTime)
testData10k$index <- 1:NROW(dplyr::arrange(testData10k,DateTime))

sd.org.10k <- round(sd(testData10k$pro),5)
mean.org.10k <- round(mean(testData10k$pro),5)

solution.space.metrics10k <- t(apply(solution.space, 1, FUN = fit.loess, mean.org.10k, sd.org.10k, testData10k))
solution.space.metrics10k <- as.data.frame(solution.space.metrics10k)
names(solution.space.metrics10k) <- c("Span","Power","Org Mean","Span-Power Mean","Mean Shift","Org Sd","Span-Power Sd","Sd Shift")

sdShift_mean <- round(mean(solution.space.metrics10k$`Sd Shift`),5)
sdShift_min <- round(min(solution.space.metrics10k$`Sd Shift`),5)
sdShift_max <- round(max(solution.space.metrics10k$`Sd Shift`),5)

meanShift_mean <- round(mean(solution.space.metrics10k$`Mean Shift`),5)
meanShift_min <- round(min(solution.space.metrics10k$`Mean Shift`),5)
meanShift_max <- round(max(solution.space.metrics10k$`Mean Shift`),5)

solution.space.metrics10k$meanShift_std <- round((solution.space.metrics10k$`Mean Shift`-meanShift_min)/(meanShift_max-meanShift_min)*100,0)
solution.space.metrics10k$sdShift_std <- round((1-(solution.space.metrics10k$`Sd Shift`-sdShift_min)/(sdShift_max-sdShift_min))*100,0) 

for (i in 1:100) {
  if(between(solution.space.metrics10k$meanShift_std[i],46, 59)) 
  { solution.space.metrics10k$meanShift_class[i] <- 1   }
  else if (between(solution.space.metrics10k$meanShift_std[i],10,45) || between(solution.space.metrics10k$meanShift_std[i],60,80))
  { solution.space.metrics10k$meanShift_class[i] <- 0  }
  else #if (between(solution.space.metrics10k$meanShift_std,0,30) || between(solution.space.metrics10k$meanShift_std,80,100))
  { solution.space.metrics10k$meanShift_class[i] <- -1  }
  
}

for (i in 1:100) {
  if(between(solution.space.metrics10k$sdShift_std[i],63,70)) 
  { solution.space.metrics10k$sdShift_class[i] <- 1   }
  else if (between(solution.space.metrics10k$sdShift_std[i],30,62) || between(solution.space.metrics10k$meanShift_std[i],70,80))
  { solution.space.metrics10k$sdShift_class[i] <- 0  }
  else 
  { solution.space.metrics10k$sdShift_class[i] <- -1  }
}

for (i in 1:100) {
  if (solution.space.metrics10k$meanShift_class[i] == 1 & solution.space.metrics10k$sdShift_class[i] == 1) {
    solution.space.metrics10k$solutionClass[i] <- 1 }
  else if (solution.space.metrics10k$meanShift_class[i] == 1 & solution.space.metrics10k$sdShift_class[i] == 0) {
    solution.space.metrics10k$solutionClass[i] <- 0 }
  else if (solution.space.metrics10k$sdShift_class[i] == 1) {
    solution.space.metrics10k$solutionClass[i] <- 0 }
  else solution.space.metrics10k$solutionClass[i] <- -1
}

heatM10k <- subset(solution.space.metrics10k,select = c(Span,Power,solutionClass))
names(heatM10k) <- c("Span","Power","SolCls10K") #Naming Matrix

######## Plotting Heatmap

plot10k <- ggplot(data = heatM10k, aes(x=Power, y=Span, fill=SolCls10K)) + geom_tile(colour = "white")  + scale_x_continuous(breaks = c(1,2,3,4,5,6,7,8,9,10))
plot10k <- plot10k + scale_y_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1)) #trans = "reverse" 
plot10k <- plot10k + scale_fill_gradientn(colours=c("darkred", "yellow","darkgreen"),guide="colorbar")
plot10k <- plot10k + ggtitle("Solution Space for 10K Dataset")
plot10k

#######################***********1K Dataset***********#####################


testData1<-read.csv("data1k.csv")
testData1k<- subset(testData1,select = c(DateTime,pro))
testData1k$DateTime<- as.POSIXct(testData1k$DateTime)
testData1k<-arrange(testData1k,DateTime)
testData1k$index <- 1:NROW(dplyr::arrange(testData1k,DateTime))

sd.org.1k <- round(sd(testData1k$pro),5)
mean.org.1k <- round(mean(testData1k$pro),5)

solution.space.metrics1k <- t(apply(solution.space, 1, FUN = fit.loess, mean.org.1k, sd.org.1k, testData1k))
solution.space.metrics1k <- as.data.frame(solution.space.metrics1k)
names(solution.space.metrics1k) <- c("Span","Power","Org Mean","Span-Power Mean","Mean Shift","Org Sd","Span-Power Sd","Sd Shift")

sdShift_mean <- round(mean(solution.space.metrics1k$`Sd Shift`),5)
sdShift_min <- round(min(solution.space.metrics1k$`Sd Shift`),5)
sdShift_max <- round(max(solution.space.metrics1k$`Sd Shift`),5)

meanShift_mean <- round(mean(solution.space.metrics1k$`Mean Shift`),5)
meanShift_min <- round(min(solution.space.metrics1k$`Mean Shift`),5)
meanShift_max <- round(max(solution.space.metrics1k$`Mean Shift`),5)

solution.space.metrics1k$meanShift_std <- round((solution.space.metrics1k$`Mean Shift`-meanShift_min)/(meanShift_max-meanShift_min)*100,0)
solution.space.metrics1k$sdShift_std <- round((1-(solution.space.metrics1k$`Sd Shift`-sdShift_min)/(sdShift_max-sdShift_min))*100,0) 

for (i in 1:100) {
  if(between(solution.space.metrics1k$meanShift_std[i],40, 60)) 
  { solution.space.metrics1k$meanShift_class[i] <- 1  }
  else if (between(solution.space.metrics1k$meanShift_std[i],30,39) || between(solution.space.metrics1k$meanShift_std[i],61,70))
  { solution.space.metrics1k$meanShift_class[i] <- 0  }
  else #if (between(solution.space.metrics1k$meanShift_std,0,30) || between(solution.space.metrics1k$meanShift_std,80,100))
  { solution.space.metrics1k$meanShift_class[i] <- -1  }
  
}

for (i in 1:100) {
  if(between(solution.space.metrics1k$sdShift_std[i],40, 60)) 
  { solution.space.metrics1k$sdShift_class[i] <- 1 }
  else if (between(solution.space.metrics1k$sdShift_std[i],30,39) || between(solution.space.metrics1k$meanShift_std[i],61,70))
  { solution.space.metrics1k$sdShift_class[i] <- 0 }
  else 
  { solution.space.metrics1k$sdShift_class[i] <- -1 }
}

for (i in 1:100) {
  if (solution.space.metrics1k$meanShift_class[i] == 1 & solution.space.metrics1k$sdShift_class[i] == 1) {
    solution.space.metrics1k$solutionClass[i] <- 1 }
  else if (solution.space.metrics1k$meanShift_class[i] == 1 & solution.space.metrics1k$sdShift_class[i] == 0) {
    solution.space.metrics1k$solutionClass[i] <- 0 }
  else if (solution.space.metrics1k$sdShift_class[i] == 1) {
    solution.space.metrics1k$solutionClass[i] <- 0 }
  else solution.space.metrics1k$solutionClass[i] <- -1
}

heatM1k <- subset(solution.space.metrics1k,select = c(Span,Power,solutionClass))
names(heatM1k) <- c("Span","Power","SolCls1K") #Naming Matrix

######## Plotting Heatmap

plot1k <- ggplot(data = heatM1k, aes(x=Power, y=Span, fill=SolCls1K)) + geom_tile(colour = "white")  + scale_x_continuous(breaks = c(1,2,3,4,5,6,7,8,9,10))
plot1k <- plot1k + scale_y_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1)) #trans = "reverse" 
plot1k <- plot1k + scale_fill_gradientn(colours=c("darkred", "yellow","darkgreen"),guide="colorbar")
plot1k <- plot1k + ggtitle("Plot for 1K Dataset")
plot1k

################################# Arranging plots on one graph ##############################

#multiplot(plot1k,plot10k,plot20k,cols=2)

grid.arrange(plot1k, plot10k, plot20k, ncol = 2)


######################## Combining Plots for all datasets ########################

heatM20k <- subset(solution.space.metrics20k,select = c(Span,Power,solutionClass))
names(heatM20k) <- c("Span","Power","SolCls20K")

heatM10kS <- subset(solution.space.metrics10k,select = c(solutionClass))
names(heatM10kS) <- c("SolCls10K")

heatM1kS <- subset(solution.space.metrics1k,select = c(solutionClass))
names(heatM1kS) <- c("SolCls1K")

solAllK <- cbind (heatM20k,heatM10kS,heatM1kS)
solAllK$Level <- solAllK$SolCls20K+solAllK$SolCls10K+solAllK$SolCls1K
solAllK

solAllK_Level <- subset(solAllK,select = c(Span,Power,Level))

plotAllK <- ggplot(data = solAllK_Level, aes(x=Power, y=Span, fill=Level)) + geom_tile(colour = "white")  + scale_x_continuous(breaks = c(1,2,3,4,5,6,7,8,9,10))
plotAllK <- plotAllK + scale_y_continuous(breaks = c(0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1)) 
plotAllK <- plotAllK + scale_fill_gradientn(colours=c("darkred", "yellow","darkgreen"),guide="colorbar", name="Solution Class")
plotAllK <- plotAllK + ggtitle("Consolidated Heatmap for all datasets")
plotAllK
