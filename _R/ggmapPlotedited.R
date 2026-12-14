#outputs .pngs of fields colored by combine
#includes google imagery basemap
library(stringr)
library(ggmap)
library(ggplot2)
library(png)
library(RJSONIO)
library(RgoogleMaps)
library(sp)
library(rgdal)
library(plotrix)
library(raster)
library(sp)
library(dismo)
library(pixmap)
library(RSAGA)
library(shapefiles)
library(colorRamps)
library(aqp)
library(plotKML)

#change the following line to your directory
setwd("C:\\Users\\MV40716\\Documents\\Premier Data csv 2013\\")
filelist <- list.files(pattern = "*.csv")

#add footer
sourceText <- "Premier Data 2013"
scriptName <- "Script: ggmapplot.R"
author <- "LHenry,MVossoughi"
footnote <- paste(sourceText, scriptName, format(Sys.time(), "%d %b %Y"), author, sep=" / ")
makeFootnote <- function(footnoteText = format(Sys.time(), "%d %b %Y"),
                         size= .7, color= grey(.5))
{
  require(grid)
  pushViewport(viewport())
  grid.text(label= footnoteText ,
            x = unit(1,"npc") - unit(2, "mm"),
            y= unit(2, "mm"),
            just=c("right", "bottom"),
            gp=gpar(cex= size, col=color))
  popViewport()
}


for(i in 1:length(filelist)){
  filedata <- read.csv(filelist[i], sep =",", header = T)
  lo <- filedata$GPSLongitude_SF
  la <- filedata$GPSLatitude_SF
  com <- filedata$Combine[!is.na(filedata$Combine)]
  
  lo <- lo[!is.na(lo)] #Remove NA values
  la <- la[!is.na(la)] #Remove NA values
  com <- com[lo != 0] #Remove 0s
  lo <- lo[lo != 0]
  la <- la[la != 0]
  
  field <- cbind(lo, la, com)
  field <- as.data.frame(field)
  
  lon = c(min(lo), max(lo))
  lat = c(min(la), max(la))
  
  #the next 4 lines find the "base map" image and store it in the Overall_Map variable
  Map = qbbox(lat,lon)
  z = min(MaxZoom(latrange=Map$latR,lonrange=Map$lonR))
  Overall_Map = get_map(location = c(left = min(lo), bottom = min(la), right = max(lo), top = max(la)), zoom = z, source = 'google', maptype = "satellite")
  Overall_Map = ggmap(Overall_Map)
  
  #n_map takes the basemap and adds our points to it
  n_map = Overall_Map + geom_point(data=field, aes(x=lo, y = la, colour = factor(com), size = I(0.5)))
  n_map = n_map + scale_color_manual(values=c("1"="red", "2"="blue", "3" = "green"), guide = guide_legend(title = "Combine"))
  name <- substr(filelist[i], 1, nchar(filelist[i])-4)
  date <- unique(filedata$GPSDate)
  title <- paste("PGF",name, date[2:3], date[3:3])
  n_map + labs(title = title, x = "Longitude", y = "Latitude")
  makeFootnote(footnote)
  #save the .png
  ggsave(file= paste(name, ".png", sep =""))