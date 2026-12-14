# HPC Metrics, Data from May - October 2013
# Matt Pustejovsky, 10 December 2013

# Goals
# 1. Measure the amount of work performed using HPC clusters
# 2. Measure the quality of work completed using HPC clusters
# 3. Measure the efficiency of HPC cluster usage

library(ggplot2)
library(lattice)
#library(MASS)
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

# Explore raw/original data

# Job.ID
length(data$Job.ID)
length(unique(data$Job.ID))
length(data$Job.ID) - length(unique(data$Job.ID)) # repeat job numbers?  Why/how?
#data$Job.ID[data$Job.ID != unique(data$Job.ID)]

data[data$Job.ID == 2030, 1:5]
data[data$Job.ID == 2031, 1:5]
data[data$Job.ID == 2032, 1:5]

# Unit
length(data$Unit)
length(unique(data$Unit)) # 37
table(data$Unit)

# User
length(data$User)
length(unique(data$User)) # 281
length(data$User) / length(unique(data$User)) # average jobs per user = 1189
#table(data$User)
JobsPerUser <- table(data$User)
str(JobsPerUser)
names(JobsPerUser)
barplot(JobsPerUser, main = "Jobs Per User", xlab = "Number of Jobs")

# Simple Bar Plot 
counts <- table(data$User)
barplot(counts, main = "Jobs per User", xlab = "User")
max(counts)
counts[which.max(counts)] # rg41578

unique(data$Name[which(data$User == "rg41578")]) # "Fry Robert"

counts <- table(data$User[data$User != "rg41578"])
barplot(counts, main = "Jobs per User", xlab = "User")

dotchart(counts)

dotplot(counts)

counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("User", "Count")
dotplot(User[order(counts$Count)] ~ Count, counts)
dotplot(User ~ Count, data = counts)
dotplot(reorder(User, Count) ~ Count, data = counts)

# Name
length(data$Name)
length(unique(data$Name)) # 274 (not 281)
length(data$Name) / length(unique(data$Name)) # 1220

# Application
length(data$Application)
length(unique(data$Application)) # 19
table(data$Application)

# Cluster.Name
length(data$Cluster.Name)
length(unique(data$Cluster.Name)) # 5
table(data$Cluster.Name)

# Queue
length(data$Queue)
length(unique(data$Queue)) # 35
table(data$Queue)

# Mail.User
length(data$Mail.User)
length(unique(data$Mail.User)) # 281

# Job.Name
length(data$Job.Name)
length(unique(data$Job.Name)) # 34805

# submit_time
length(data$submit_time)
length(unique(data$submit_time)) # 187
data$submit_time[1:10] # only the dates were transfered, not the times

# start_time
length(data$start_time)
length(unique(data$start_time)) # 185 - only the dates were transfered, not the times
data$start_time[1:10] # need entire date + time (hh:mm:ss)

# end_time
length(data$end_time)
length(unique(data$end_time)) # 192 - only the dates were transfered, not the times

# Name.of.Month - need to exclude Jan and Nov
length(data$Name.of.Month)
length(unique(data$Name.of.Month)) # 8
table(data$Name.of.Month)

# pend_time
length(data$pend_time)
length(unique(data$pend_time)) # 7808

# run_time (seconds)
length(data$run_time)
length(unique(data$run_time)) # 21886

# num_nodes (number of nodes used on the job)
length(data$num_nodes)
length(unique(data$num_nodes)) # 58

counts <- table(data$num_nodes)
barplot(counts, main = "Nodes Distribution", xlab = "Nodes")
max(counts)
counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("Node", "Count")
dotplot(Node ~ Count, data = counts)
dotplot(reorder(Node, Count) ~ Count, data = counts)

# num_cpus
length(data$num_cpus)
length(unique(data$num_cpus)) # 125

counts <- table(data$num_cpus)
barplot(counts, main = "CPU Distribution", xlab = "CPUs")
max(counts)
counts <- as.data.frame(counts)
head(counts)
names(counts) <- c("CPUs", "Count")
dotplot(reorder(CPUs, Count) ~ Count, data = counts)


# Core.Seconds (= run time x num_cpus)
length(data$Core.Seconds)
length(unique(data$Core.Seconds)) # 37076

# Core.Hours (= Core.Seconds / (60)^2)
length(data$Core.Hours)
length(unique(data$Core.Hours)) # 37076 - same as Core.Seconds - why???  Same measure, just different units

plot(data$Core.Hours, data$Core.Seconds)

# Cluster.Name.1
length(data$Cluster.Name.1)
length(unique(data$Cluster.Name.1)) # 6
table(data$Cluster.Name) # use this one
table(data$Cluster.Name.1) # this one has 13 missing values - why?

# Status
length(data$Status)
length(unique(data$Status)) # 3
table(data$Status) # 13 missing values - same as Cluster.Name.1?  Should not have 13 missing values

# Exit.Status - code for why job stopped (don't know how coded - will investigate)
length(data$Exit.Status)
length(unique(data$Exit.Status)) # 47
table(data$Exit.Status) 
table(data$Exit.Status, data$Status) 

# create censor code from Status
data$StatusCode <- rep(NA, length(data$Status))
data$StatusCode[data$Status == "DONE"] <- 1
data$StatusCode[data$Status == "EXIT"] <- 0
table(data$Status, data$StatusCode, useNA = "ifany") # 13 missing coded as NA


# clean data:  remove admins, months outside of study, and non-CFD/FEA jobs

# exclude User (racfid) = "__XXXXXa" or "clsadmin" - adminstrators (both have 8 character User IDs)
# table(data$User)
# data <- subset(data, nchar(User) != 8)
# table(data$User)
# numbers didn't match after removing administators

data$Admin <- rep(0, length(data$User))
#data$Admin[data$User == "clsadmin"] <- 1
data$Admin[nchar(data$User) == 8] <- 1
data$User[data$Admin == 1]
table(data$Admin)
table(nchar(data$User))
data[data$User == "clsadmin", 1:5]

dim(data)
data <- subset(data, Admin == 0 )
dim(data)

# slide 3
#data$Name.of.Month <- factor(data$Name.of.Month, 
#                             levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))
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

dim(data)
data <- subset(data, Type != "UNK")
dim(data)

table(data$Type, data$Name.of.Month)

#data$TypeMonthUser <- with(data, paste(Type, Name.of.Month, User, sep="-"))
#UniqueTypeMonthUser <- unique(data$TypeMonthUser)
#UniqueType <- substring(UniqueTypeMonthUser, 1, 3)
#UniqueMonth <- substring(UniqueTypeMonthUser, 5, 7)
#table(UniqueType, UniqueMonth)

#UniqueTypeMonth <- data.frame(Type = UniqueType, Month = UniqueMonth)
#UniqueTypeMonth$Month <- factor(UniqueTypeMonth$Month, 
#                             levels = c("May", "Jun", "Jul", "Aug", "Sep", "Oct"))
#table(UniqueTypeMonth$Type, UniqueTypeMonth$Month)

# Note: There were a total of 281 unique users. These numbers show how many users logged on and ran jobs each month.
#length(unique(data$User)) # was 281 after excluding bad months; now 275 after exclusing adminstrators

# slide 4

#aggregate(data$Core.Hours, by = list(data$Name.of.Month), FUN = sum, na.rm = TRUE)
#sum(data$Core.Hours)

# slide 6
#table(data$Name.of.Month)
#sum(table(data$Name.of.Month))

# slide 7
#table(data$Name.of.Month[data$Status == "EXIT"])
#sum(table(data$Name.of.Month[data$Status == "EXIT"]))

# slides 6, 7 and 8 "Total Jobs Submitted"... seperates out gti (DSM) from CFD
# slides 9 and 10 Core-Hours are just May to Sep (not Oct)
# would like something by Jan 30 for VDV meeting on at day at 8:00 AM

# try data mining with "rpart"

data.rp <- rpart(Surv(Core.Hours, StatusCode) ~ Type + num_nodes + num_cpus, data =  data, cp = 1e-5)
# Life times must be > 0

qplot(Core.Hours, data = data, bindwidth = 0.5, xlim = c(0, 12.5))

length(data$Core.Hours[data$Core.Hours == 0]) # 239 equal to 0 (why/how can time = 0?)

data.rp <- rpart(Surv(Core.Hours, StatusCode) ~ Type + num_nodes + num_cpus, data =  data[data$Core.Hours > 0, ], cp = 1e-5)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00033)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

plot(data.rpp)
text(data.rpp, all = TRUE, use.n = TRUE, fancy = TRUE, cex= 0.9)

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
# note 2 lines on each plot - what variable explains them???

# use run_time instead (Core.Hours includes num_cpus)

data.rp <- rpart(Surv(run_time, StatusCode) ~ Type + num_nodes + num_cpus, data =  data, cp = 1e-5)
# Life times must be > 0

qplot(run_time, data = data, bindwidth = 1, , xlim = c(0, 10000))
# some very extreme values!
max(data$run_time) # 6389943 seconds - covert to hours (divide by 60^2)

# convert run_time from seconds to hours

length(data$run_time[data$run_time == 0]) # 239 equal to 0 (why/how can time = 0?)

data.rp <- rpart(Surv(run_time, StatusCode) ~ Type + num_nodes + num_cpus, data =  data[data$run_time > 0, ], cp = 1e-4)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00027)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

plotTitle <- "Recursive Partitioning Results for ln(run_time)"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)

plotTitle <- "run_time versus num_cpus by Type"
qplot(num_cpus, run_time, data=data, color=Status, size=I(2)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()

plotTitle <- "ln(run_time) versus num_cpus by Type"
qplot(num_cpus, log(run_time), data=data, color=Status, size=I(2)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()

plotTitle <- "ln(run_time) versus ln(num_cpus) by Type"
qplot(log(num_cpus), log(run_time), data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()

plotTitle <- "ln(run_time) versus ln(num_cpus) by Type"
qplot(num_cpus, run_time, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()

plotTitle <- "ln(run_time) versus ln(num_cpus) by Type"
qplot(log(num_cpus), log(run_time), data=data, size=I(4), alpha=I(1/5)) + 
  facet_grid(Status ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()
# removing color didn't help - seemed to have hurt actually - lost ability to see side by side

# use axis commands to log scale


plotTitle <- "run_time versus Exit Status by Type for Status = EXIT"
qplot(Exit.Status, run_time, data=data[data$Status == "EXIT", ], color=Type, size=I(2)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  theme_bw()
# should determine what the Exit Codes mean

str(data.rpp)
table(data.rpp$where)

#temp <- snip.rpart(pfit2, 6)
km <- survfit(Surv(run_time, StatusCode) ~ data.rpp$where, data[data$run_time > 0, ])
plot(km, lty = 1:10, mark.time = FALSE, xlab = "run_time", ylab = "%Complete")
legend(5e+06, 1, paste('node', c(4, 7, 8, 9, 11, 12, 15, 17, 18, 19)), lty = 1:10)

table(data$num_cpus, data$Type)
table(data$num_cpus[data$run_time > 0, ], data$Type[data$run_time > 0, ], data.rpp$where)

#make a ggplot with faceting based on data.rpp$where to show the variables/distribution for each group
#color code by status (time on the x-axis or y-axis?) - histograms and density plots
#fitted values from rpp data.frame?
# what is the mean of each node (where) - fit and exp(fit)?  [should match tree diagram]

# compare DONE vs EXIT times for each node - table "where" versus run_time by Status


data$run_time_hours <- data$run_time/(60^2)

plotTitle <- "run_time (hours) versus num_cpus by Type"
qplot(num_cpus, run_time_hours, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()


data.rp <- rpart(Surv(run_time_hours, StatusCode) ~ Type + num_nodes + num_cpus, data =  data[data$run_time_hours > 0, ], cp = 1e-4)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00027)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

plotTitle <- "Recursive Partitioning Results for ln(run_time_hours)"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)


# some EDA

plotTitle <- "num_nodes versus num_cpus by Type"
qplot(num_cpus, num_nodes, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  #scale_x_log10() +
  #scale_y_log10() +
  theme_bw()

plotTitle <- "num_nodes versus num_cpus by Type"
qplot(num_cpus, num_nodes, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()

table(data$num_cpus[data$run_time > 0, ], data$Type[data$run_time > 0, ], data.rpp$where)

str(data)
str(data.rpp)

km <- survfit(Surv(run_time_hours, StatusCode) ~ data.rpp$where, data[data$run_time_hours > 0, ])
plot(km, lty = 1:10, mark.time = FALSE, xlab = "run_time", ylab = "%Complete")
legend(1250, 1, paste('node', c(4, 7, 8, 9, 11, 12, 15, 17, 18, 19)), lty = 1:10)

str(km)
names(km)

# try adding more variables

data.rp <- rpart(Surv(run_time_hours, StatusCode) ~ Type + num_nodes + num_cpus + Cluster.Name + Application,
                 data =  data[data$run_time_hours > 0, ], cp = 1e-4)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00017)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

plotTitle <- "Recursive Partitioning Results for run_time_hours"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)


data.rp <- rpart(Surv(run_time_hours, StatusCode) ~ Type + num_nodes + num_cpus + Cluster.Name,
                 data =  data[data$run_time_hours > 0, ], cp = 1e-4)
summary(data.rp)

plotcp(data.rp)

data.rpp <- prune(data.rp, cp = 0.00028)
data.rpp

plot(data.rpp)
text(data.rpp, digits = 5)

plotTitle <- "Recursive Partitioning Results for run_time_hours"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)

0.25/(60^2) # use for smalles possible value > 0 (seconds to hours)

min(data$run_time)
min(data$run_time[data$run_time != 0])

data.rp <- rpart(Surv(run_time_hours + 0.25/(60^2), StatusCode) ~ Type + num_nodes + num_cpus,
                 data =  data, cp = 1e-4)
plotcp(data.rp)
data.rpp <- prune(data.rp, cp = 0.00027)
data.rpp
plotTitle <- "Recursive Partitioning Results for run_time_hours"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)

table(data.rpp$where)

table(data$Type, data$num_cpus, data.rpp$where)

aggregate(run_time_hours ~ Status, data = data, FUN = mean)
aggregate(run_time_hours ~ Status + data.rpp$where, data = data, FUN = mean)
data.agg <- aggregate(run_time_hours ~ Status + data.rpp$where, data = data, FUN = mean)
str(data.agg)

names(data.agg) <- c("Status", "where", "run_time_hours")
qplot(where, run_time_hours, data = data.agg, color = Status, size=I(4)) + theme_bw()

plotTitle <- "num_nodes versus num_cpus by Type"
qplot(num_cpus, num_nodes, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_wrap(. ~ data.rpp$where) +
  labs(title = paste(plotTitle)) +
  theme_bw()

data$where <- data.rpp$where

ggplot(data, aes(x=run_time_hours, colour=Status, group=Status)) + 
  geom_density(fill=NA) +
  facet_wrap(~ where) +
  theme_bw()

plotTitle <- "Histograms for run_time_hours by Status Overlaid"
ggplot(data, aes(x=run_time_hours)) + 
  geom_histogram(data=subset(data, Status == "DONE"), fill = "red", alpha = 0.2) +
  geom_histogram(data=subset(data, Status == "EXIT"), fill = "blue", alpha = 0.2) +
  labs(title = paste(plotTitle, "(1 = Red, 2 = Blue)")) + 
  facet_wrap(~ where) +
  theme_bw()

library(lattice)
# kernel density plots by factor level 
densityplot(~ run_time_hours | where,
            bw = 100,
            data = data,
            groups = Status,
            main = "Density Plot by Node",
            xlab = "Run Time (hours)")

plotTitle <- "run_time (hours) versus num_cpus by Node"
qplot(num_cpus, run_time_hours, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_wrap(~ where) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  #scale_x_log10() +
  #scale_y_log10() +
  theme_bw()

plotTitle <- "run_time (hours) versus num_cpus by Node"
qplot(num_cpus, run_time_hours, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_wrap(~ where) +
  labs(title = paste(plotTitle)) +
  #scale_colour_gradientn(colours = rainbow(7)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()

table(data$where) # 4, 7, 8, 9, 11, 12, 15, 17, 18, 19
data4 <- data[data$where == 4, ]
with(data4, table(Type, num_cpus))

data7 <- data[data$where == 7, ]
with(data7, table(Type, num_cpus))

data8 <- data[data$where == 8, ]
with(data8, table(Type, num_cpus))

data9 <- data[data$where == 9, ]
with(data9, table(Type, num_cpus))

data11 <- data[data$where == 11, ]
with(data11, table(Type, num_cpus))

data12 <- data[data$where == 12, ]
with(data12, table(Type, num_cpus))

data15 <- data[data$where == 15, ]
with(data15, table(Type, num_cpus))

data17 <- data[data$where == 17, ]
with(data17, table(Type, num_cpus))

data18 <- data[data$where == 18, ]
with(data18, table(Type, num_cpus))

data19 <- data[data$where == 19, ]
with(data19, table(Type, num_cpus))

# Potential next steps:
# 1. Why time = 0?  Need fractions of seconds for jobs that immediately Exited?
# 2. Exit Status codes = ?
# 3. Explore Cluster Name and Application
# 4. Dig deeper