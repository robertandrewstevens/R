library(ggplot2)
library(lubridate)
CO2.bcs<-read.table("fldav_bcs.csv", sep=",", skip=64)
colnames(CO2.bcs)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.bcs$lat<-23.3
CO2.bcs$lon<-(-110.2)
CO2.bcs$stn<-"bcs"
CO2.chr<-read.table("fldav_chr.csv", sep=",", skip=64)
colnames(CO2.chr)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.chr$lat<-2.0
CO2.chr$lon<-(-157.3)
CO2.chr$stn<-"chr"
CO2.ker<-read.table("fldav_ker.csv", sep=",", skip=64)
colnames(CO2.ker)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.ker$lat<-(-29.2)
CO2.ker$lon<-(-177.9)
CO2.ker$stn<-"ker"
CO2.kum<-read.table("fldav_kum.csv", sep=",", skip=64)
colnames(CO2.kum)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.kum$lat<-19.5
CO2.kum$lon<-(-154.8)
CO2.kum$stn<-"kum"
CO2.ljo<-read.table("fldav_ljo.csv", sep=",", skip=64)
colnames(CO2.ljo)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.ljo$lat<-32.9
CO2.ljo$lon<-(-117.3)
CO2.ljo$stn<-"ljo"
CO2.mlf<-read.table("fldav_mlf.csv", sep=",", skip=64)
colnames(CO2.mlf)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.mlf$lat<-19.5
CO2.mlf$lon<-(-155.6)
CO2.mlf$stn<-"mlf"
CO2.nzd<-read.table("fldav_nzd.csv", sep=",", skip=64)
colnames(CO2.nzd)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.nzd$lat<-(-41.4)
CO2.nzd$lon<-174.9
CO2.nzd$stn<-"nzd"
CO2.ptb<-read.table("fldav_ptb.csv", sep=",", skip=64)
colnames(CO2.ptb)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.ptb$lat<-71.3
CO2.ptb$lon<-(-156.6)
CO2.ptb$stn<-"ptb"
CO2.sam<-read.table("fldav_sam.csv", sep=",", skip=64)
colnames(CO2.sam)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.sam$lat<- (-14.2)
CO2.sam$lon<-(-170.6)
CO2.sam$stn<-"sam"
CO2.spo<-read.table("fldav_spo.csv", sep=",", skip=64)
colnames(CO2.spo)<-c("date", "time", "day", "decdate", "n", "flg", "co2")
CO2.spo$lat<- (-90.0)
CO2.spo$lon<-0
CO2.spo$stn<-"spo"

CO2.all<-rbind(CO2.bcs,CO2.chr,CO2.ker,CO2.kum,CO2.ljo,CO2.mlf,CO2.nzd,CO2.ptb,CO2.sam,CO2.spo)

CO2.all$date<-as.Date(CO2.all$date)
qplot(date, co2, data=subset(CO2.all, stn != "ljo"), colour=stn, geom="line") + facet_wrap(~stn, ncol=1) 
