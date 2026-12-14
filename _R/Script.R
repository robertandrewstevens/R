read.MTG.file <- function(filename){
        # read CAN data csv file format
        # extract the ID, Date and Time from the filename
        filenamelen = nchar(filename)
        fileTimeend = filenamelen - 4
        fileTimestart = fileTimeend - 5 
        fileDateend = fileTimestart - 2 
        fileDatestart = fileDateend - 7
        fileIDend = fileDatestart - 2
        fileIDstart = 1
        fileID = substring(filename, fileIDstart, fileIDend)
        fileDate = substring(filename, fileDatestart, fileDateend)
        fileTime = substring(filename, fileTimestart, fileTimeend)
        # read the header on line 3
        filehead = read.csv(filename, header=F, skip=2, nrows=1, as.is = TRUE)
        filehead[1] = "Line"
        filehead[2] = "Time"
        # read in the data starting on line 9
        filedata = read.csv(filename, header=F, skip=8)
        # assign variable names and file ID, Date and Time
        names(filedata) = filehead
        filedata$fileID = fileID
        filedata$fileDate = fileDate
        filedata$fileTime = fileTime
        filedata
}
read.MTG2 <- function (combine.method = "rbind") {
        # read MTG csv files in a directory
        # use combine.method = "rbind" if files have the same variables (the default, hopefully)
        # use combine.method = "merge" if discover files have different variables (might take longer and have to sort later or add to this script)
        filelist <- list.files(pattern = "*.csv")
        for (i in 1:length(filelist)) {
                  filedata = read.MTG.file(filelist[i])
              if (i == 1) {
                        batchdata = filedata
                  }
              else if(combine.method == "rbind") {
                        batchdata = rbind(batchdata, filedata)
                  }
                  else {
                        batchdata = merge(batchdata, filedata, all=TRUE)
                  }
        }
        batchdata
}
plot.MTG.var <- function(MTGdata, xname = deparse(substitute(MTGdata))) {
        for (i in 2:length(MTGdata)) {
                png(paste("plot-", i - 1, ".png", sep=""))
                plot(MTGdata[, i], ylab=names(MTGdata[i]), main=xname)
                dev.off()
        }
}
Clean.MTG4 <- function(MTG){
        # Clean up the MTG data - remove bad data (set to 'NA')
        # Define upper limits
        Limit_Speed <- 500
        Limit_Heading <- 361
        Limit_Latitude <- 100
        Limit_Longitude <- 0
        Limit_GPS_Time <- 250000
        Limit_GPS_Date <- 5e+05
        Limit_GPS_Altitude <- 5000
        Limit_MG_Temperature <- -100
        #
        colnames(MTG) <- gsub(" ", "_", colnames(MTG)) # take out any spaces in the variable names
        #
        MTG <- within(MTG, {
                #
                # Standard GPS signals
                #
                if(!is.null(MTG$Speed)) {
                        Speed[Speed > Limit_Speed] <- NA
                }
                else if(!is.null(MTG$GroundSpeed)) {
                        Speed <- GroundSpeed
                        Speed[Speed > Limit_Speed] <- NA
                        rm(GroundSpeed)
                }
                #
                Heading[Heading > Limit_Heading] <- NA
                #
                # Tractors labeled MTG Latitude as 'MG_Latitude' and SF Latitude as 'Latitude' - switch to make consistent with other machines
                if(!is.null(MTG$MG_Latitude)) { 
                        SF_Latitude <- Latitude
                        Latitude <- MG_Latitude
                        rm(MG_Latitude)
                }
                Latitude[Latitude > Limit_Latitude] <- NA
                #
                # Tractors labeled MTG Longitude as 'MG_Longitude' and SF Longitude as 'Longitude' - switch to make consistent with other machines
                if(!is.null(MTG$MG_Longitude)) {  
                        SF_Longitude <- Longitude
                        Longitude <- MG_Longitude
                        rm(MG_Longitude)
                }
                Longitude[Longitude > Limit_Longitude] <- NA
                #
                if(!is.null(MTG$GPS_Time)) {
                        GPS_Time[GPS_Time > Limit_GPS_Time] <- NA
                        GPS_Time[GPS_Time == 0] <- NA
                }
                else if(!is.null(MTG$GPSTime)) {
                        GPS_Time <- GPSTime
                        GPS_Time[GPS_Time > Limit_GPS_Time] <- NA
                        GPS_Time[GPS_Time == 0] <- NA
                        rm(GPSTime)
                }
                #
                GPS_Date[GPS_Date > Limit_GPS_Date] <- NA
                GPS_Date[GPS_Date == 0] <- NA

                #
                if(!is.null(MTG$GPSAlt)) {
                        GPS_Altitude <- GPSAlt
                        GPS_Altitude[GPS_Altitude > Limit_GPS_Altitude] <- NA
                        rm(GPSAlt)
                }
                else if(!is.null(MTG$GPS_Altitiude)) {
                        GPS_Altitude <- GPS_Altitiude
                        GPS_Altitude[GPS_Altitude > Limit_GPS_Altitude] <- NA
                        rm(GPS_Altitiude)
                }
                MG_Temperature[MG_Temperature < Limit_MG_Temperature] <- NA
                #
                # Tractor CAN messages (later - if needed)
                #
        })
        MTG
}
list.files(pattern = "*.csv")
getwd()

MTG789844 <- read.MTG2("merge")
