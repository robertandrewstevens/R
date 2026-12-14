#Load required librarys
library(ggplot2)
library(rmarkdown)
library(data.table)

setwd("~\\DataExploration")

#Classifier fields to evalutae
classifierNames = c("Prod. Vs. Yield Eval","Level 2 Productivity","Engine Power Eval","Level 2 Power Utilization","Rotor Efficiency","Harvest Fuel Efficiency","Field Transport Efficiency","Levle 2 Fuel Efficiency","Total Shoe Loss","Total Sep Loss","Roll Level 1","Pitch Level 1","Level 2 Losses","Harvest/Headland Turn Km Ratio ","Unload Ratio ","Productive Time Ratio ","Idle Time","Idle Waiting To Unload ","Field Transport ","Level 2 Logistics","Level 3 Composite Score")
matlabNames = c("vtCOPBRProdYieldEval","vtCOPBRLevel2Productivity","vtCOPBREnginePowerEval","vtCOPBRLevel2PowerUtilization","vtCOPBRRotorEfficiency","vtCOPBRHarvestFuleEfficiency","vtCOPBRFieldTransportationEfficiency","vtCOPBRLevel2FuelEfficiency","vtCOPBRTotalShoeLoss","vtCOPBRTotalSepLoss","vtCOPBRRollLevel1","vtCOPBRPitchLevel1","vtCOPBRLevel2Losses","vtCOPBRHarvestHeadlandTurnRatio","vtCOPBRUnloadRatio","vtCOPBRProductiveTimeRatio","vtCOPBRIdleTime","vtCOPBRIdleWaitingToUnload","vtCOPBRFieldTransport","vtCOPBRLevel2Logistics","vtCOPBRLevel3CompositeScore")
hadoopColumnNames = c("pye","gpscore","epe","puscore","re","hfe","fte","fescore","tshl","tsel","rl1","pl1","glscore","hhtr","ur","ptr","it","iwtu","ft","loscore","opscore")

#Load the Data from source file which contains data for all the classifiers
file <- "DataTuningBreakout.csv"
hadoopData <- fread(file, header = TRUE)

for(i in 1:length(hadoopColumnNames)) {
      currentColumnName <- hadoopColumnNames[i] 
      currentClassifier <- classifierNames[i]
      currentVar <- matlabNames[i]
	  
	  #Retrieive subset from all Hadoop Data
	  currentData <- subset(hadoopData, select = c("model","crop",currentColumnName))
	  #Change column name for consistency
	  setnames(currentData,currentColumnName,"dataColumn")
	  
      #Create docx output from provided RMD file
	  cat("Begin Processing", currentColumnName, "with index =",i)
      render(input="EdaV2.Rmd", output_format="word_document", output_file=paste(currentColumnName, "_EdaV2.docx", sep=""))
	  
	  #Revert column name change and write results to CSV output
	  setnames(currentData,"dataColumn",currentColumnName)
	  write.table(currentData, file=paste(currentColumnName,"_raw.csv", sep=""), sep=",", col.names=TRUE, row.names=FALSE);

	  rm(currentData)
}
