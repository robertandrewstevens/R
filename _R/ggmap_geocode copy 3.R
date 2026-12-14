# Package 'ggmap'
# August 29, 2013
# Title A package for spatial visualization with Google Maps and OpenStreetMap
# Version 2.3
# Date 2013-03-09
# Author David Kahle <david.kahle@gmail.com>, Hadley Wickham <h.wickham@gmail.com>
# Maintainer David Kahle <david.kahle@gmail.com>
# Description ggmap allows for the easy visualization of spatial data and models
# on top of Google Maps, OpenStreetMaps, Stamen Maps, or CloudMade Maps using ggplot2.

library(ggmap)

# geocode:  geocodes a location using Google Maps
geocode("Baylor University")
geocode("1600 Pennsylvania Avenue, Washington DC")
geocode("1600 Pennsylvania Avenue, Washington DC", messaging = TRUE)
geocode("the white house", messaging = TRUE)
geocode("the eiffel tower")
geocode(c("baylor university", "salvation army Waco"))
geocode(c("baylor university", "the Vatican"))
geocode(c("baylor university", "the Vatican"), output = "latlona")
geocode(c("baylor university", "the Vatican"), output = "more")
geocode("the eiffel tower", output = "all")
geocodeQueryCheck()

# careful in running this...
#library(stringr)
#ads <- unique(crime$address)[1:120]
#ads <- paste(ads, ", houston, texas", sep = "")
#ads <- str_trim(ads)
#gc <- geocode(ads)
