## HPC Metrics, Data from May - October 2013
# Robert A. Stevens, 29 January 2014

## Goals
# 1. Measure the amount of work performed using HPC clusters
# 2. Measure the quality of work completed using HPC clusters
# 3. Measure the efficiency of HPC cluster usage

# Load libraries
library(ggplot2)
library(lattice)
library(rpart)
library(rpart.plot)
library(rattle)
library(survival)

# Manually removed 14 obviously bad rows of data from XLSX/CSV file

setwd("C:\\Users\\rs62172\\Documents\\HpcMetrics\\")
data <- read.csv("HPC_Cluster_Data (May 13 - Oct 13)_cleaned2.csv", header = TRUE, sep = ",", as.is = TRUE)
dim(data)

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

## Clean the data:  remove admins, months outside of study, and non-CFD/FEA jobs

# exclude User (racfid) = "__XXXXa" or "clsadmin" - adminstrators (both have 8 character User IDs, not 7)
data$Admin <- rep(0, length(data$User))
data$Admin[nchar(data$User) == 8] <- 1
data$User[data$Admin == 1]
data <- subset(data, Admin == 0 )
dim(data)

# "Data from May - October 2013" - remove other months (Jan, Nov, Dec)
data <- subset(data, (Name.of.Month == "May" ) |
                     (Name.of.Month == "Jun" ) |
                     (Name.of.Month == "Jul" ) |
                     (Name.of.Month == "Aug" ) |
                     (Name.of.Month == "Sep" ) |
                     (Name.of.Month == "Oct" ) )
data$Name.of.Month <- factor(data$Name.of.Month, 
                             levels = c("May", "Jun", "Jul", "Aug", "Sep", "Oct"))
dim(data)

# Determine whether FEA, CFD, or other (UNK) and remove other
# FEA:  Queue = "*fea*" or "Abaqus" or "Abaqus_7"
# CFD:  Quene = "gti" or "*cfd*" (gti = DSM = Dynamic Simulation Modeling)

data$Type <- rep("UNK", length(data$Queue))
data$Type[grepl("fea", data$Queue)] <- "FEA"
data$Type[grepl("Abaqus", data$Queue)] <- "FEA"
data$Type[grepl("cfd", data$Queue)] <- "CFD"
data$Type[grepl("gti", data$Queue)] <- "CFD"

data <- subset(data, Type != "UNK")
dim(data)

# A quick check
table(data$Type, data$Name.of.Month)

# create censor code from Status:
# DONE = 1 (observed completion time)
# EXIT = 0 (completion time is greater than reported time, since job stopped before finishing)
data$StatusCode <- rep(NA, length(data$Status))
data$StatusCode[data$Status == "DONE"] <- 1
data$StatusCode[data$Status == "EXIT"] <- 0
table(data$Status, data$StatusCode, useNA = "ifany") # 13 missing coded as NA

## Explore data

# A little graphical Exploratory Data Analysis (EDA) - could do a lot more if time

plotTitle <- "num_nodes versus num_cpus by Type"
qplot(num_cpus, num_nodes, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  theme_bw()

# Interesting - why do we see two diverging lines for both CFD and FEA?  What explains that?

plotTitle <- "num_nodes versus num_cpus by Type on log-log scale"
qplot(num_cpus, num_nodes, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_grid(. ~ Type) +
  labs(title = paste(plotTitle)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()

# Now see two parallel lines for both CFD and FEA and the "outliers" are more apparent

# Try data mining with "rpart"

# Times must be > 0

min(data$run_time)
min(data$run_time[data$run_time != 0])

# convert from seconds to hours
data$run_time_hours <- data$run_time/(60^2)

# Add a tiny amount of time to hours so don't ingore records with 0 time
# Try 0.25 seconds converted to hours
0.25/(60^2)

data.rp <- rpart(Surv(run_time_hours + 0.25/(60^2), StatusCode) ~ Type + num_nodes + num_cpus,
                 data =  data, cp = 1e-4)
plotcp(data.rp)

# Prune tree to 7 nodes
data.rpp <- prune(data.rp, cp = 0.00066)
data.rpp

plotTitle <- "Recursive Partitioning Results for run_time_hours"
prp(data.rpp, type=2, nn=TRUE, fallen.leaves=TRUE,
    faclen=0, varlen=0, shadow.col="grey", branch.lty=3, main = plotTitle)

table(data.rpp$where)
data$where <- data.rpp$where

# Terminal nodes = 4, 10, 11, 12, 26, 27, 7
# But "where" = 3, 5, 6, 9, 11, 12, 13 (don't understand why - need to research this)
# Until then, use "brute force"

data3 <- data[data$where == 3, ]
with(data3, table(Type, num_cpus))

data5 <- data[data$where == 5, ]
with(data5, table(Type, num_cpus))

data6 <- data[data$where == 6, ]
with(data6, table(Type, num_cpus))

data9 <- data[data$where == 9, ]
with(data9, table(Type, num_cpus))

data11 <- data[data$where == 11, ]
with(data11, table(Type, num_cpus))

data12 <- data[data$where == 12, ]
with(data12, table(Type, num_cpus))

data13 <- data[data$where == 13, ]
with(data13, table(Type, num_cpus))

# where =  3:  CFD with  7 <= num_cpus <= 1280 (Node =  4)
# where =  5:  FEA with 15 <= num_cpus <=  320 (Node = 10)
# where =  6:  FEA with  8 <= num_cpus <=   14 (Node = 11)
# where =  9:  FEA with       num_cpus =     1 (Node = 12)
# where = 11:  FEA with       num_cpus =     6 (Node = 26)
# where = 12:  FEA with  2 <= num_cpus <=    4 (Node = 27)
# where = 13:  CFD with  1 <= num_cpus <=    6 (Node =  7)

# Let's try to visualize this:

km <- survfit(Surv(run_time_hours + 0.25/(60^2), StatusCode) ~ where, data)
plot(km, lty = 1:7, col = 1:7, mark.time = FALSE, xlab = "run_time_hours", ylab = "% Not Complete", xlim=c(0, 150))
legend(100, 1, paste('where =', c(3, 5, 6, 9, 11, 12, 13)), lty = 1:7, col = 1:7)

plotTitle <- "run_time_hours versus num_cpus by where"
qplot(num_cpus, run_time_hours, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_wrap(~ where) +
  labs(title = paste(plotTitle)) +
  theme_bw()

plotTitle <- "run_time_hours versus num_cpus by where on log-log scale"
qplot(num_cpus, run_time_hours, data=data, color=Status, size=I(4), alpha=I(1/5)) + 
  facet_wrap(~ where) +
  labs(title = paste(plotTitle)) +
  scale_x_log10() +
  scale_y_log10() +
  theme_bw()

data.agg <- aggregate(run_time_hours ~ Status + where, data = data, FUN = mean)
data.agg

dotplot(as.factor(where) ~ run_time_hours, data = data.agg, 
        group = Status,
        cex= 2, 
        main = "Average run_time_hours by where (DONE = blue, EXIT = pink)")

# Potential next steps:
# 1. Why does time = 0 sometimes?  Need fractions of seconds for jobs that immediately Exited?
# 2. Exit Status codes = ?
# 3. Does it matter that there are duplicate job numbers?  Is there information contained in them, e.g. sequence?
# 4. Remove extreme user (rg41578 = Fry Robert) and other extreme values?
# 5. Understand why some key values are missing - do that indicate a "bad" record that should be removed?
# 6. Explore Cluster Name and Application
# 7. Look at pending time?
# 8. Get data for a whole year?
# 9. Dig deeper, e.g. why do we see trends/shapes in the data?
# Then focus on the 3 goals