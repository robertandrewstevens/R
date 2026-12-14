# HPC Metrics, Data from May - October 2013
# Matt Pustejovsky, 10 December 2013

# Goals
# 1. Measure the amount of work performed using HPC clusters
# 2. Measure the quality of work completed using HPC clusters
# 3. Measure the efficiency of HPC cluster usage

library(ggplot2)
library(lattice)
library(MASS)
library(rpart)
library(rpart.plot)
library(rattle)
library(survival)
#library(XLConnect)

# removed 14 bad rows of data:
# 1141, 106372, 106377, 107650, 141067, 152261, 152264, 319514, 319518, 319642, 321358, 322158, 322161 + ??????

setwd("C:\\Users\\rs62172\\Documents\\HpcMetrics\\")
list.files()

#wb <- loadWorkbook("HPC_Cluster_Data (May 13 - Oct 13).xlsx") # Error: OutOfMemoryError (Java): Java heap space
#data.test <- readWorksheet(wb, sheet = 1)

data <- read.csv("HPC_Cluster_Data (May 13 - Oct 13)_cleaned2.csv", header = TRUE, sep = ",", as.is = TRUE)
str(data)
names(data)

# Job.ID
# Unit
# User
# Name
# Application
# Cluster.Name
# Queue
# Mail.User
# Job.Name
# submit_time
# start_time
# end_time
# Name.of.Month
# pend_time
# run_time
# num_nodes
# num_cpus
# Core.Seconds
# Core.Hours
# Cluster.Name.1
# Status
# Exit.Status

# Job.ID
length(data$Job.ID)
length(unique(data$Job.ID))
length(data$Job.ID) - length(unique(data$Job.ID)) # repeat job numbers?
data$Job.ID[data$Job.ID != unique(data$Job.ID)]

data[data$Job.ID == 2030, ]
data[data$Job.ID == 2031, ]
data[data$Job.ID == 2032, ]

# Unit
length(data$Unit)
length(unique(data$Unit))
table(data$Unit)

# User
length(data$User)
length(unique(data$User))
length(data$User) / length(unique(data$User)) # average jobs per user
table(data$User)
JobsPerUser <- table(data$User)
str(JobsPerUser)
names(JobsPerUser)
barplot(JobsPerUser, main = "Jobs Per User", xlab = "Number of Jobs")

# Simple Bar Plot 
counts <- table(data$User)
barplot(counts, main = "Jobs per User", xlab = "User")
max(counts)
counts[which.max(counts)] # rg41578

unique(data$Name[which(data$User == "rg41578")])

counts <- table(data$User[data$User != "rg41578"])
barplot(counts, main = "Jobs per User", xlab = "User")

dotchart(counts)


dotplot(counts)
dotplot(order(counts))

counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("User", "Count")
dotplot(User[order(counts$Count)] ~ Count, counts)
dotplot(User ~ Count, data = counts)
dotplot(reorder(User, Count) ~ Count, data = counts)


# exclude User (racfid) = "__XXXXXa" or "clsadmin" - adminstrators (both have 8 character User IDs)
# table(data$User)
# data <- subset(data, nchar(User) != 8)
# table(data$User)
# numbers didn't match after removing administators

# Name
length(data$Name)
length(unique(data$Name))
length(data$Name) / length(unique(data$Name))

# Application
length(data$Application)
length(unique(data$Application))
table(data$Application)

# Cluster.Name
length(data$Cluster.Name)
length(unique(data$Cluster.Name))
table(data$Cluster.Name)

# Queue
length(data$Queue)
length(unique(data$Queue))
table(data$Queue)

# Mail.User
length(data$Mail.User)
length(unique(data$Mail.User))

# Job.Name
length(data$Job.Name)
length(unique(data$Job.Name))

# submit_time
length(data$submit_time)
length(unique(data$submit_time))

# start_time
length(data$start_time)
length(unique(data$start_time))

data$start_time[1:3] # need entire date + time (hh:mm:ss)

# end_time
length(data$end_time)
length(unique(data$end_time))

# Name.of.Month - need to exclude Jan and Nov
length(data$Name.of.Month)
length(unique(data$Name.of.Month))
table(data$Name.of.Month)

# pend_time
length(data$pend_time)
length(unique(data$pend_time))

# run_time (seconds)
length(data$run_time)
length(unique(data$run_time))

# num_nodes (number of nodes used on the job)
length(data$num_nodes)
length(unique(data$num_nodes))

counts <- table(data$num_nodes)
barplot(counts, main = "Nodes Distribution", xlab = "Nodes")
max(counts)
counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("Node", "Count")
dotplot(reorder(Node, Count) ~ Count, data = counts)

# num_cpus
length(data$num_cpus)
length(unique(data$num_cpus))

counts <- table(data$num_cpus)
barplot(counts, main = "CPU Distribution", xlab = "CPUs")
max(counts)
counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("CPUs", "Count")
dotplot(reorder(CPUs, Count) ~ Count, data = counts)


# Core.Seconds (= run time x num_cpus)
length(data$Core.Seconds)
length(unique(data$Core.Seconds))

# Core.Hours
length(data$Core.Hours)
length(unique(data$Core.Hours)) # same as Core.Seconds - why???  Same measure, just different units

plot(data$Core.Hours, data$Core.Seconds)

# Cluster.Name.1
length(data$Cluster.Name.1)
length(unique(data$Cluster.Name.1))
table(data$Cluster.Name) # use this one
table(data$Cluster.Name.1) # this one has 13 missing values - why?

# Status
length(data$Status)
length(unique(data$Status))
table(data$Status) # 13 missing values - same as Cluster.Name.1?  Should not have 13 missing values

# Exit.Status - code for why job stopped (don't know how coded - will investigate)
length(data$Exit.Status)
length(unique(data$Exit.Status))
table(data$Exit.Status) 
table(data$Exit.Status, data$Status) 

data$StatusCode <- rep(0, length(data$Status))
data$StatusCode[data$Status == "DONE"] <- 1
table(data$Status, data$StatusCode)

# slide 3
data$Name.of.Month <- factor(data$Name.of.Month, 
                             levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))
# No Feb, Mar, Apr - Why???
# "Data from May - October 2013" - but Jan and Nov data are included - can we get a full year?

data <- subset(data, (Name.of.Month == "May" ) |
                     (Name.of.Month == "Jun" ) |
                     (Name.of.Month == "Jul" ) |
                     (Name.of.Month == "Aug" ) |
                     (Name.of.Month == "Sep" ) |
                     (Name.of.Month == "Oct" ) )

data$Name.of.Month <- factor(data$Name.of.Month, 
                             levels = c("May", "Jun", "Jul", "Aug", "Sep", "Oct"))


counts <- table(data$Name.of.Month)
counts
barplot(counts, main = "Month Distribution", xlab = "Month")

# how do you determine FEA vs. CFD?

table(data$Cluster.Name.1, data$Queue)

# FEA:  Queue = "*fea*" or "Abaqus" or "Abaqus_7"
# CFD:  Quene = "gti" or "*cfd*" (gti = DSM = Dynamic Simulation Modeling)

table(data$Queue)
cbind(unique(data$Queue))

data$Type <- rep("UNK", length(data$Queue))
data$Type[grepl("fea", data$Queue)] <- "FEA"
data$Type[grepl("Abaqus", data$Queue)] <- "FEA"
data$Type[grepl("cfd", data$Queue)] <- "CFD"
data$Type[grepl("gti", data$Queue)] <- "CFD"

table(data$Queue, data$Type)

table(data$Type, data$Name.of.Month)

data$TypeMonthUser <- with(data, paste(Type, Name.of.Month, User, sep="-"))
UniqueTypeMonthUser <- unique(data$TypeMonthUser)
UniqueType <- substring(UniqueTypeMonthUser, 1, 3)
UniqueMonth <- substring(UniqueTypeMonthUser, 5, 7)
table(UniqueType, UniqueMonth)

UniqueTypeMonth <- data.frame(Type = UniqueType, Month = UniqueMonth)
UniqueTypeMonth$Month <- factor(UniqueTypeMonth$Month, 
                             levels = c("May", "Jun", "Jul", "Aug", "Sep", "Oct"))
table(UniqueTypeMonth$Type, UniqueTypeMonth$Month)

# Note: There were a total of 281 unique users. These numbers show how many users logged on and ran jobs each month.
length(unique(data$User)) # was 281 after excluding bad months; now 275 after exclusing adminstrators








# slide 4

aggregate(data$Core.Hours, by = list(data$Name.of.Month), FUN = sum, na.rm = TRUE)
sum(data$Core.Hours)

# slide 6
table(data$Name.of.Month)
sum(table(data$Name.of.Month))

# slide 7
table(data$Name.of.Month[data$Status == "EXIT"])
sum(table(data$Name.of.Month[data$Status == "EXIT"]))


# slides 6, 7 and 8 "Total Jobs Submitted"... seperates out gti (DSM) from CFD




# slides 9 and 10 Core-Hours are just May to Sep (not Oct)


# would like something by Jan 30 for VDV meeting on at day at 8:00 AM



# try data mining with "rpart"


data.rp <- rpart(Surv(Core.Hours, StatusCode) ~ Type + num_nodes + num_cpus, data =  data, cp = 1e-5)
# Life times must be > 0

qplot(Core.Hours, data = data, bindwidth = 0.5, xlim = c(0, 12.5))

length(data$Core.Hours[data$Core.Hours == 0]) # 262 equal to 0 (why/how can time = 0?)

data.rp <- rpart(Surv(Core.Hours, StatusCode) ~ Type + num_nodes + num_cpus, data =  data[data$Core.Hours > 0, ], cp = 1e-5)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00033)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

fancyRpartPlot(data.rpp) # Error: extra=104 is illegal (for method="exp")

plotTitle <- "Recursive Partitioning Results for ln(Core Hours)"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)

exp(0.18)
exp(1.6)

plotTitle <- "num_cpus versus num_nodes by Type"
qplot(num_cpus, num_nodes, data=data, color=Core.Hours, alpha=I(1/4), size=I(2)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()

