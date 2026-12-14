#install.packages('ggplot2')
#install.packages('maps')
#install.packages('ggmap')
#install.packages('colorRamps')

library(ggplot2)     # Used for several of the plots
library(maps)        # Required for correct Lon/Lat projections for ggplot2 coord_map()
library(plyr)        # Used for sorting dataframe to make sure in the correct order
library(ggmap)       # Used for Google Earth style plots
library(colorRamps)  # for matlab.like(...)
library(RODBC)
library(scales)
library(fields)
library(xlsx)
library(doBy)
conn <- odbcConnect("HWX")
Field_fleet <- sqlQuery(conn, "SELECT *
  FROM db_harvestanalytics.wds_full_processed_output
WHERE serialnumber  IN ('1H0S680SKE0767018', '1H0S670SJE0766785', '1H0S670SCE0766991')", believeNRows = FALSE)
field_table <- table(as.character(Field_fleet$field ))
write.csv(field_table, "frequency_table_Kieser.csv")

Field_fleet$yield2 <- with(Field_fleet, ifelse(ms %in% c(4, 5), yield, NA)) # make non ms = 4/5 pro values NA

AgVariationYield<- summaryBy(yield2 ~ crop + field, data = Field_fleet,
                             FUN = function(x){c(quantile(x, 0.8, na.rm = TRUE),quantile(x, 0.2, na.rm = TRUE), quantile(x, 0.8, na.rm = TRUE)-quantile(x, 0.2, na.rm = TRUE))})  



write.csv(AgVariationYield, "yield_table2_Kieser.csv")

Field_fleet$a2 <- with(Field_fleet, ifelse(ms %in% c(4, 5), a, NA)) # make non ms = 4/5 pro values NA

AgVariationElevation<- summaryBy(a2 ~ crop + field, data = Field_fleet,
                             FUN = function(x){c(quantile(x, 0.8, na.rm = TRUE),quantile(x, 0.2, na.rm = TRUE), quantile(x, 0.8, na.rm = TRUE)-quantile(x, 0.2, na.rm = TRUE))})  
write.csv(AgVariationElevation, "Elevation_table2_Kieser.csv")

field_count <-length(field_table)
field_names <-AgVariationElevation$field

for (i in 1:field_count) {    
  field_name <- field_names[i] 
Field_1 <- subset(Field_fleet, field == field_name)
plotTitle <- paste("Kieser", field_name)

mapLon <- with(Field_1, (min(lon, na.rm = TRUE) + max(lon, na.rm = TRUE))/2)
mapLat <- with(Field_1, (min(lat, na.rm = TRUE) + max(lat, na.rm = TRUE))/2)
mapLon_v <- c(with(Field_1, min(lon, na.rm = TRUE)),with(Field_1, max(lon, na.rm = TRUE)))
mapLat_v <- c(with(Field_1, min(lat, na.rm = TRUE)),with(Field_1, max(lat, na.rm = TRUE)))

map <- get_googlemap(center = c(lon = mapLon, lat = mapLat), zoom = 14, maptype = 'hybrid', size = c(450,450), scale = 4)

Lon_min <- signif(min(mapLon_v)-0.001, digits=5)
Lon_max <- signif(max(mapLon_v),digits=5)
Lat_min <- signif(min(mapLat_v), digits=6)
Lat_max <- signif(max(mapLat_v),digits=5)

increment_el <-round((max(Field_1$a,na.rm = TRUE)-min(Field_1$a,na.rm = TRUE))/11, digit =1)
values_el <- round(seq(min(Field_1$a,na.rm = TRUE), max(Field_1$a,na.rm = TRUE), increment_el), digits =1)


#Collecting all plots in pdf
if (i==1){pdf("Kieser_elevation_all_Fields_rv2.pdf")}

print(ggmap(map) + 
        geom_point(data = Field_1, aes(x = lon, y = lat, color = a), shape = 1, size = 0.1,
                   alpha = I(1)) +
        labs(title = paste(plotTitle,": Elevation (m)"), x = "Longitude", y = "Latitude") +
        theme(plot.title = element_text(size = rel(0.8), colour = "black"), axis.title.x=element_text(size = rel(1), colour = "black"), axis.title.y=element_text(size = rel(1), colour = "black"),
              axis.text = element_text(size = rel(0.7), colour = "black")) +
        scale_colour_gradientn(colours = tim.colors(64), breaks = values_el,
                               guide = guide_colorbar(barwidth = 1, barheight = 16)) + 
        scale_x_continuous(breaks = pretty(c(Lon_min, Lon_max),5), lim= c(Lon_min,Lon_max)) +
        scale_y_continuous(breaks = pretty(c(Lat_min, Lat_max),7), lim= c(Lat_min,Lat_max)) )

}
dev.off()


