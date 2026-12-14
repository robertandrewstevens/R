# copbrChannels.R
# compare Session data to specs
# by Robert A. Stevens, 9/14/14

# TODO
# 1. Read in specs, reformat if necessary (avoid manual editing if possible)
# 2. Read in data file and calculate metrics
# 3. Merge specs and metrics and compare
# 4. Write out comparison report
# 5. Adapt for multiple files for a VIN and show improvement over time
# 6. Adapt for all file - report by VIN

suppressWarnings(library(plyr)) # for 'arrange' function to sort dataframe
suppressWarnings(library(stringr)) # for 'str_trim' to strip of trailing spaces

# change to JDTIC Data Server path
setwd("~/") # for running on default working directory on PC
#setwd("//FWAGNAS01-PHYS/JDTIC_Data/COPBR/MongoDB-Queries/KPIs")
#setwd("C:/Program Files/MongoDB 2.6 Standard/bin")

# change names of input files if they change
dataFile <- "1H0S680SJE0766646_1411404833813.csv"
dataTable <- read.csv(dataFile, header = TRUE, as.is = TRUE)
names(dataTable)

specFile <- "COPBR_message_list_unedited.csv"
specTable <- read.csv(specFile, header = TRUE, as.is = TRUE)
str(specTable)
names(specTable)[1] <- "Level"
names(specTable)[17] <- "Note"
specTable <- specTable[1:119, ] # only 119 rows of values (4 blank rows at the end)

with(specTable, cbind(Representation.name, min, max, unit)) # extra spaces at the end of some variables
# "vtCOPBRCombinedShoeLoss "
# "vtCOPBRCombinedSepLoss " 

specTable$Representation.name <- str_trim(specTable$Representation.name)

# find link for making a table of metrics, make the table and then merge with specTable

is.wholenumber <-
  function(x, tol = .Machine$double.eps^0.5)  abs(x - round(x)) < tol

my.summary <- function(my.data) {
  # input a vector of numbers
  Records <- length(my.data)
  Missing <- sum(is.na(my.data))
  if(Records == Missing) {
    Min <- NA
    Max <- NA
    Range <- NA
    Mean <- NA
    StDev <- NA
  } else {
    Min <- min(my.data, na.rm = TRUE)
    Max <- max(my.data, na.rm = TRUE)
    Range <- Max - Min
    if(is.wholenumber(Min) & is.wholenumber(Max)) digits <- 0
    else {
      minChar <- nchar(gsub("(.*\\.)|([0]*$)", "", as.character(Min)))
      maxChar <- nchar(gsub("(.*\\.)|([0]*$)", "", as.character(Max)))
      digits <- max(minChar, maxChar)
    }
    #digits <- max(nchar(as.character(Min)), nchar(as.character(Max))) - 1
    #if(!is.integer(Range)) digits <- digits - 1
    Mean <- round(mean(my.data, na.rm = TRUE), digits)
    StDev <- round(sd(my.data, na.rm = TRUE), digits)
  }
  data.frame(
    Records,
    Missing,
    Min,
    Max,
    Range,
    Mean,
    StDev
    )
}
  
testSum <- my.summary(as.numeric(dataTable$vtCOPBRWheelSpeed)) # test my.summary
print(testSum)

my.summary(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount))
min(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount))
max(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount))


max(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount)) - min(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount))
is.integer(max(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount)) - min(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount)))

is.wholenumber(max(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount)) - min(as.numeric(dataTable$vtCOPBRShoeLossLeftStrikeCount)))


myMin <- min(as.numeric(dataTable$vtCOPBRWheelSpeed))
myMin
nchar(gsub("(.*\\.)|([0]*$)", "", as.character(myMin)))


myMax <- max(as.numeric(dataTable$vtCOPBRWheelSpeed))
myMax
nchar(gsub("(.*\\.)|([0]*$)", "", as.character(myMax)))

nchar(as.character(myMin))
nchar(as.character(myMax))
max(nchar(as.character(myMin)), nchar(as.character(myMax)))

minChar <- gsub(".", "", as.character(myMin))
minChar
nchar(minChar)
maxChar <- gsub(".", "", as.character(myMax))
maxChar
nchar(maxChar)


summary(as.numeric(dataTable$vtCOPBRProdYieldEval))
my.summary(as.numeric(dataTable$vtCOPBRProdYieldEval))
my.summary(as.numeric(dataTable$vtCOPBRProdYieldEval))$Min


for(i in 1:dim(specTable)[1]) { #
  if(!specTable$Representation.name[i] %in% c("farm", "client", "field", "", "name")) {
    with(specTable, cat("\n", Representation.name[i], " with specs min = ", min[i], ", max = ", max[i], ", units = ", unit[i], "\n", sep = ""))
    found <- FALSE
    for(j in 1:length(names(dataTable))) {
      if(specTable$Representation.name[i] == names(dataTable)[j]) {
        found <- TRUE
        if(specTable$unit[i] %in% c("ASCII", "", "day", "month", "y", "state")) {
          Count <- table(dataTable[, j], useNA = "ifany")
          print(cbind(Count))
        } else {
          # plot
          dataSummary <- my.summary(as.numeric(dataTable[, j]))
          print(dataSummary)
          # test min/max out of bounds conditions
          if(dataSummary$Records == dataSummary$Missing) cat("ALLL VALUES ARE MISSING!\n")
          if(!is.na(dataSummary$Range) & dataSummary$Range == 0) cat("ALL VALUES ARE THE SAME!\n")
          if(!is.na(dataSummary$Min) & dataSummary$Min < specTable$min[i]) cat("MIN IS LESS THAN SPEC!\n")
          if(!is.na(dataSummary$Max) & dataSummary$Max > specTable$max[i]) cat("MAX IS GREATER THAN SPEC!\n")
        }
        break
      }
    }
    if(!found) cat("Not found in data.\n")
  }
}
