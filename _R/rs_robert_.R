
#load libraries

library(tm)
library(Snowball)
library(RWeka)
library(RWekajars)
library(ggplot2)


library("topicmodels")

library(rbenchmark)
library(lda)
library(ggplot2)
library(reshape2)
library(Hmisc)
require(rggobi)

#load libraries
library(lattice)
library(latticeExtra)
library(pastecs)

library(drc)
library(Deducer)
library(rgl)
library(latticist)
library(rpart.plot)
library(rbenchmark)
library(reshape)
library(rattle)
library(foreach)
library(doSNOW)

library(RJDBC)
library(C50)

library(car)
library(infotheo)
library(FSelector)
library(CORElearn)
require(Hmisc, quietly=TRUE)
library(Hmisc)
library(RHANA)

options( java.parameters = "-Xmx800m" )

#drv<-JDBC("com.sap.db.jdbc.Driver", "C:/ngdbc/ngdbc.jar")


constructQuery<-function(table, from, to, timegranularity, time, aggregate){
  projectionlist<-list()
  
  suffix<-paste('_',time,'_',aggregate)
  for (i in from:to)   projectionlist[[(i-from+1)]]<-paste('"MEASURE', i, '_', timegranularity, '_', time, '_', aggregate,'"', sep='')
  #for (i in from:to)   projectionlist[[(i-from+1)]]<-paste('"DTC_CODE', i, '_', timegranularity, time, aggregate,'"', sep='')
  projectionstring<-do.call("paste", c(projectionlist, sep = ", "))
  #sql <- paste('select "MC_ID", "ANALYSIS_DATE", "NATIVE_PIN", "TARGET_TRCT", ', projectionstring, ' from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_', table, '"', sep="")
  sql <- paste('select "MC_ID", "ANALYSIS_DATE", "NATIVE_PIN", "TARGET_RE210793", ', projectionstring, ' from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_', table, '"', sep="")
  return (sql)
}

getFrame<-function(sql){
  

  conn<-dbConnect(drv, "jdbc:sap:zlabquanta4.uu.deere.com:30315", "USER", "PASS")
  frame<-dbGetQuery(conn, sql)
  dbDisconnect(conn)
  conn<-NULL
  rm(conn)
  gc()
  return(frame)
}




computeIG<-function(frame, table, from, to, timegranularity, time, aggregate){  
  target<-frame$TARGET_RE210793
  #target<-frame$TARGET_TRCT
  filename<-paste("c:/R/descr", table, from, to, timegranularity, time, aggregate,  ".txt", sep="_")
  #sink(filename)
  #print(describe(frame))
  rtframe<-data.frame(table=character(), featurenumber=integer(), from=integer(), to=integer(), time=integer(), timegranularity=character(),  aggregate=character(), discretized=logical(), gain=double(), failure=integer(), nonfailure=integer(), tractors= integer(), stringsAsFactors=FALSE)


for ( i in 1:(ncol(frame)-4)){
  
  t1<-frame[,4+i]
  
  #t1<-frame[is.na(frame$TARGET_TRCT),4+i]
  #t2<-frame[frame$TARGET_TRCT %in% 1, 4+i]
  
  subset<-frame[!is.na(frame[,4+i]),]
  
  nonfailures<-nrow(subset[subset$TARGET_RE210793==0,])
  failures<-nrow(subset[subset$TARGET_RE210793==1,])
  tractors<-length(unique(subset$NATIVE_PIN))
  print(i)
  
  l<-length(na.omit(unique(t1)))
  if (l<2){
    print("only constant/null")
    rtframe[nrow(rtframe)+1,]<-c(table, (from+i-1), from, to, time, timegranularity, aggregate, FALSE, -1.0, failures, nonfailures, tractors)
  }
  else if (l>8){
    
    #if (length(unique(t1))>2&&length(unique(t2))>2){
    print("discretized")
    t1disc<-cut2(t1, g=50)
    df<-as.data.frame(cbind(t1disc, target))
    #weight<-information.gain(t1disc~., df)
    ig<-attrEval(target~., df, estimator="InfGain")
    #print(weight)
    print(ig)
    rtframe[nrow(rtframe)+1,]<-c(table, (from+i-1), from, to, time, timegranularity, aggregate, TRUE, ig, failures, nonfailures, tractors)
    
  }
  else{
    
    
    print("distinct values")
    df<-as.data.frame(cbind(t1, target))
    weight<-information.gain(t1~., df)
    ig<-attrEval(t1~., df, estimator="InfGain")
    print(weight)
    print(ig)
   rtframe[nrow(rtframe)+1,]<-c(table, (from+i-1), from, to, time, timegranularity, aggregate, FALSE, ig, failures, nonfailures, tractors)
    
    
  }
  
  
}
  
  sink()
  
  return(rtframe)
}


iterateAnalysis<-function(table, from, to){
  resultframe<-data.frame(table=character(), featurenumber=integer(),  from=integer(), to=integer(), time=integer(), timegranularity=character(), aggregate=character(), discretized=logical(), gain=double(), failure=integer(), nonfailure=integer(), tractors= integer(), stringsAsFactors=FALSE)
  for (agg in c('AVG', 'MIN', 'MAX')){
  #for (agg in c('MAX')){
  #for (agg in c('')){
    
    for (i in 1:1){
      sql<-constructQuery(table, from, to, "DAY", i, agg)
      
      frame<-getFrame(sql)
     # print(str(frame))
      
      newres<-computeIG(frame, table, from, to, "DAY", i, agg)
      resultframe<-rbind(resultframe, newres)
    }
    
    #3
    for (i in 3:3){
      sql<-constructQuery(table, from, to, "WEEK", i, agg)
      print(sql)
      frame<-getFrame(sql)
      newres<-computeIG(frame, table, from, to, "WEEK", i, agg)
      resultframe<-rbind(resultframe, newres)
    }
    
   
    
  }
  return(resultframe)
}


#rf1<-iterateAnalysis("MC_MEASURE1_50", 1, 50)
#write.csv(rf1, "C:/R/rf1.csv")
#rf2<-iterateAnalysis("MC_MEASURE51_100", 51, 100)
#write.csv(rf2, "C:/R/rf2.csv")
#rf3<-iterateAnalysis("MC_MEASURE101_150", 101, 150)
#write.csv(rf3, "C:/R/rf3.csv")
#rf4<-iterateAnalysis("MC_MEASURE151_200", 151, 200)
#write.csv(rf4, "C:/R/rf4.csv")



inputdf<-data.frame(table=character(), from=integer(), to=integer(), timegranule=character(), timeslot=integer(), aggregation=character(), stringsAsFactors=FALSE)
table<-"MC_MEASURE1_50"
from<-1
to<-50
for (agg in c('AVG', 'MIN', 'MAX')){
  
  for (i in 5:5){
    inputdf[nrow(inputdf)+1,]<- c(table, from, to, "DAY", i, agg)
  }
  
  #3
  for (i in 5:5){
    inputdf[nrow(inputdf)+1,]<- c(table, from, to, "WEEK", i, agg)
  }

}


## Parallel calculations using snow derived functions in parallel
library(parallel)

# Creating "4" local workers 
localWorkers <- 8
cl <- makeCluster(localWorkers)
clusterSetRNGStream(cl)

# Initializing workers with the required package and the data
clusterEvalQ(cl, 
{
  library(FSelector)
  NULL
})
#clusterExport(cl, "d")

# User defined function for Info Gain calculation
ig <- function(i)
{
  row<-inputdf[i,]
  sql<-constructQuery(row[,1], as.integer(row[,2]), as.integer(row[,3]), row[,4], as.integer(row[,5]), row[,6])
  
  #frame<-getFrame(sql)
  
  dr<-JDBC("com.sap.db.jdbc.Driver", "/usr/sap/JDH//ngdbc.jar")
  conn<-dbConnect(dr, "jdbc:sap: 199.197.58.101:30315", "USER", "PASS")
  frame<-dbGetQuery(conn, sql)
  dbDisconnect(conn)
  conn<-NULL
  dr<-NULL
  rm(dr)
  rm(conn)
  gc()
  # pri 
  newres<-computeIG(frame, row[,1], as.integer(row[,2]), as.integer(row[,3]), row[,4], as.integer(row[,5]), row[,6])
  return(newres)
}





clusterExport(cl, "getFrame")
clusterExport(cl, "constructQuery")
clusterExport(cl, "inputdf")
clusterExport(cl, "dbConnect")
clusterExport(cl, "dbDisconnect")
clusterExport(cl, "dbGetQuery")
clusterExport(cl, "JDBC")
clusterExport(cl, "computeIG")
clusterExport(cl, "cut2")
clusterExport(cl, "attrEval")
clusterExport(cl, "information.gain")

# Calling "clusterApply" for parallel computing
system.time(IGPar <- clusterApply(cl,1:nrow(inputdf),ig))
stopCluster(cl)

combined<-IGPar[[1]]
for (i in 2:length(IGPar)) combined<-rbind(combined, IGPar[[i]])





table<-"MC_MEASURE1_50"
from<-1
to<-50
i<-1
agg<-"AVG"


rf5<-iterateAnalysis("DTC_DAY_1_100", 1, 50)
rf6<-iterateAnalysis("DTC_DAY_1_100", 51, 100)


write.csv(rf5, "C:/R/rf5.csv")
write.csv(rf6, "C:/R/rf6.csv")

frame<-getFrame('select "MC_ID", "ANALYSIS_DATE", "NATIVE_PIN", "TARGET_RE210793", "MEASURE48_DAY_1_AVG",  "NATIVE_PIN" from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_MC_MEASURE1_50"')
frame<-getFrame('select "MC_ID", "ANALYSIS_DATE", "NATIVE_PIN", "TARGET_RE210793", "MEASURE23_DAY_1_MAX",  "NATIVE_PIN" from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_MC_MEASURE1_50"')

trydf<-getFrame('SELECT  "MEASURE127_WEEK_3_MIN", "TARGET_TRCT", "NATIVE_PIN" from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_MC_MEASURE101_150"')


trydf<-getFrame('SELECT  "MEASURE151_WEEK_4_MAX", "TARGET_TRCT", "NATIVE_PIN" from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_MC_MEASURE151_200"')

str(trydf)
describe(trydf[!is.na(trydf$MEASURE8_DAY_1_MAX),])

t1disc<-trydf[,1]
t1disc<-cut2(trydf[,1], g=5)
df<-as.data.frame(cbind(t1disc, trydf[,2]))
colnames(df)[2]<-'target'
weight<-information.gain(target~., df)
ig<-attrEval(target~., df, estimator="InfGain")
print(weight)
print(ig)


d1<-na.omit(df[target==1,7])
d2<-na.omit(electricframe[target==0,7])
describe(frame[target==0,5]<9)
plot(density(d1))
plot(density(d2))
plot(table(d1))
plot(table(d2))


counts<-table(frame[,4], frame[,5])
barplot(counts, legend=rownames(counts))
warning<sql = 'select TKT_ID, counter, normalized from "MDOEHRING"."$TA_DT_TKT_IDX" where TKT_ID in (select TKT_ID from (select TKT_ID, count(*) c from "MDOEHRING"."$TA_DT_TKT_IDX" where globalcount>0 and type=\'NOUN_GROUP\' group by TKT_ID) where c>2) and globalcount>0 order by TKT_ID, counter'
sql2 = 'select top 20 * from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_DTC_DAY_1_100"'

sql5 <- paste('select "MC_ID", "ANALYSIS_DATE", "NATIVE_PIN", "TARGET_TRCT", "MEASURE97_DAY_1_MAX", "MEASURE97_DAY_1_MIN" from "_SYS_BIC"."EXT-DS-ADMMKCP-7R/ATTR_VIEW_MC_MEASURE51_100"', sep="")



