# Downloading Yahoo stock prices in R
# http://stackoverflow.com/questions/3507744/downloading-yahoo-stock-prices-in-r

# original
library(tseries)  
tckk <-c("MSFT","C","VIA/B","MMM") # ticker names defined  
tckk
numtk <-length(tckk)
numtk
ustart <-"2000-12-30" #start date
ustart
uend <-"2007-12-30" # end date
uend
all_dat<-list()#empty list to fill in the data  
all_dat
for(i in 1:numtk) {
  xxx <- get.hist.quote(instrument = tckk[i], start=ustart, end=uend, quote = c("Open", "High", "Low", "Close"), provider = "yahoo", compression = "m")  
  all_dat[[i]] <- xxx
}
dim(all_dat)
all_date

# Answer 1
library(quantmod)
library(plyr)
symbols <- c("MSFT","C","VIA/B","MMM")

#1
l_ply(symbols, function(sym) try(getSymbols(sym))) 
symbols <- symbols[symbols %in% ls()]

#2
sym.list <- llply(symbols, get) 

#3
data <- xts()
for(i in seq_along(symbols)) {
  symbol <- symbols[i]
  data <- merge(data, get(symbol)[,paste(symbol, "Close", sep=".")])
}

# Answer 2
URL <- "http://ichart.finance.yahoo.com/table.csv?s=SPY"
dat <- read.csv(URL)
dat$Date <- as.Date(dat$Date, "%Y-%m-%d")
dat

# Answer 3
library(fImport)
fecha1<-"03/01/2009"
fecha2<-"02/02/2010"
Sys.time()
y < -format(Sys.time(), "%y")
m <- format(Sys.time(), "%m")
d <- format(Sys.time(), "%d")
fecha3 <- paste(c(m,"/",d,"/","20",y), collapse="")
fecha3
write.table(yahooSeries("GCI", from=fecha1, to=fecha2), file = "GCI.txt", sep="\t", quote = FALSE, eol="\r\n", row.names = TRUE)
write.table(yahooSeries("GCI", from=fecha2, to=fecha3), file = "GCIupdate.txt", sep="\t", quote = FALSE, eol="\r\n", row.names = TRUE)
GCI<-read.table("GCI.txt")
GCI1<-read.table("GCIupdate.txt")
GCI<-rbind(GCI1,GCI)
GCI<-unique(GCI)
write.table(GCI, file = "GCI.txt", sep="\t", quote = FALSE, eol="\r\n", row.names = TRUE)

