# http://eriqande.github.io/rep-res-web/lectures/making-maps-with-R.html
# data at https://github.com/eriqande/rep-res-course/tree/master/data

# Making Maps with R

# Intro

# For a long time, R has had a relatively simple mechanism, via the maps package, for making simple outlines of maps and plotting lat-long points and paths on them.

# More recently, with the advent of packages like sp, rgdal, and rgeos, R has been acquiring much of the functionality of traditional GIS packages (like ArcGIS, etc). This is an exciting development, but not always easily accessible for the beginner, as it requires installation of specialized external libraries (that may, on some platforms, not be straightforward) and considerable familiarity with GIS concepts.

# More recently, a third approach to convenient mapping, using ggmap has been developed that allows the tiling of detailed base maps from Google Earth or Open Street Maps, upon which spatial data may be plotted. Today, we are going to focus on mapping using base maps from R's tried and true maps package and also using the ggmap package. We won't cover the more advanced GIS-related topics nor using rgdal, or sp to plot maps with different projections, etc. Nor will cover the somewhat more simplified approach to projections using the mapproj package.

# As in our previous explorations in this course, when it comes to plotting, we are going to completely skip over R's base graphics system and head directly to Hadley Wickham's ggplot2 package. Hadley has included a few functions that make it relatively easy to interact with the data in R's maps package, and of course, once a map layer is laid down, you have all the power of ggplot at your fingertips to overlay whatever you may want to over the map. ggmap is a package that goes out to different map servers and grabs base maps to plot things on, then it sets up the coordinate system and writes it out as the base layer for further ggplotting. It is pretty sweet, but does not support different projections.

# Today's Goals

# 1. Introduce readers to the map outlines available in the maps package
#    - Show how to convert those data into data frames that ggplot2 can deal with
#    - Discuss some ggplot2 related issues about plotting things.
# 2. Use ggmap to make some pretty decent looking maps

# I feel that the above twp topics should cover a large part of what people will need for making useful maps of field sites, or sampling locations, or fishing track lines, etc.

# For today we will be skipping how to read in traditional GIS "shapefiles" so as to minimize the number of packages that need installation, but keep in mind that it isn't too hard to do that in R, too.

# Prerequisites

# You are going to need to install a few extra packages to follow along with this lecture.

# these are packages you will need, but probably already have.
# Don't bother installing if you already have them
install.packages(c("ggplot2", "devtools", "dplyr", "stringr"))

# some standard map packages.
install.packages(c("maps", "mapdata"))

# the github version of ggmap, which recently pulled in a small fix I had
# for a bug 
devtools::install_github("dkahle/ggmap")

# Load up a few of the libraries we will use

library(ggplot2)
library(ggmap)
library(maps)
library(mapdata)
library(magrittr) # function "%>%"
library(dplyr) # function "select"
library(colorRamps) # for matlab.like(...)

# ggmap

# The ggmap package is the most exciting R mapping tool in a long time! You might be able to get better looking maps at some resolutions by using shapefiles and rasters from naturalearthdata.com but ggmap will get you 95% of the way there with only 5% of the work!
  
# Three examples

# - I am going to run through three examples. Working from the small spatial scale up to a larger spatial scale.
#   1. Named "sampling" points on the Sisquoc River from the "Sisquoctober Adventure"
#   2. A GPS track from a short bike ride in Wilder Ranch.
#   3. Fish sampling locations from the coded wire tag data base.

# How ggmap works

# - ggmap simplifies the process of downloading base maps from Google or Open Street Maps or Stamen Maps to use in the background of your plots.

# - It also sets the axis scales, etc, in a nice way.

# - Once you have gotten your maps, you make a call with ggmap() much as you would with ggplot()

# - Let's do by example.

# Sisquoctober

# - Here is a small data frame of points from the Sisquoc River.

#sisquoc <- read.table("data/sisquoc-points.txt", sep = "\t", header = TRUE)
#sisquoc <- read.table("sisquoc-points.txt", sep = ",", header = TRUE)
HA <- read.csv("field_82_3.csv", header = TRUE, as.is = TRUE)
#sisquoc
str(HA)

# note that ggmap tends to use "lon" instead of "long" for longitude.

# - ggmap typically asks you for a zoom level, but we can try using ggmap's make_bbox function:
  
#sbbox <- make_bbox(lon = sisquoc$lon, lat = sisquoc$lat, f = 0.1)
sbbox <- make_bbox(lon = HA$lon, lat = HA$lat, f = 0.1)
sbbox
sbbox[1] # left
sbbox[2] # bottom
sbbox[3] # right
sbbox[4] # top

# - Now, when we grab the map ggmap will try to fit it into that bounding box. Let's try:
  
# First get the map. By default it gets it from Google.  I want it to be a satellite map
sq_map <- get_map(location = sbbox, maptype = "satellite", source = "google")
#> Warning: bounding box given to google - spatial extent only approximate.
#> converting bounding box to center/zoom specification. (experimental)
#> Map from URL : http://maps.googleapis.com/maps/api/staticmap?center=34.75309,-119.751995&zoom=16&size=640x640&scale=2&maptype=satellite&language=en-EN&sensor=false
ggmap(sq_map) + geom_point(data = HA, mapping = aes(x = lon, y = lat), color = "red")
#> Warning: Removed 3 rows containing missing values (geom_point).

# - Nope! That was a fail, but we got a warning about it too. (Actually it is a little better than before because I hacked ggmap a bit.) Let's try using the zoom level. Zoom levels go from 3 (world scale to 20 (house scale)).

# compute the mean lat and lon
#ll_means <- sapply(sisquoc[2:3], mean)
ll_means <- sapply(HA[ , c("lon", "lat")], mean)
ll_means
sq_map2 <- get_map(location = ll_means,  maptype = "satellite", source = "google", zoom = 16)
#> Map from URL : http://maps.googleapis.com/maps/api/staticmap?center=34.753117,-119.751324&zoom=15&size=640x640&scale=2&maptype=satellite&language=en-EN&sensor=false
ggmap(sq_map2) + 
  geom_point(data = HA, color = "red", size = 4) +
  scale_x_continuous(limits = c(sbbox[1], sbbox[3])) +
  scale_y_continuous(limits = c(sbbox[2], sbbox[4])) 

ggmap(sq_map2) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = 3) +
  scale_x_continuous(limits = c(sbbox[1], sbbox[3])) +
  scale_y_continuous(limits = c(sbbox[2], sbbox[4])) +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) 

#  geom_text(data = HA, aes(label = paste("  ", as.character(name), sep="")), angle = 60, hjust = 0, color = "yellow")

# - That is decent. How about if we use the "terrain" type of map:
  
sq_map3 <- get_map(location = ll_means,  maptype = "terrain", source = "google", zoom = 16)
#> Map from URL : http://maps.googleapis.com/maps/api/staticmap?center=34.753117,-119.751324&zoom=15&size=640x640&scale=2&maptype=terrain&language=en-EN&sensor=false
ggmap(sq_map3) + 
  geom_point(data = HA, color = "red", size = 4) 
  #geom_text(data = sisquoc, aes(label = paste("  ", as.character(name), sep="")), angle = 60, hjust = 0, color = "yellow")

ggmap(sq_map3) + 
  geom_point(data = HA, aes(x = lon, y = lat, color = pro), size = 3) +
  scale_x_continuous(limits = c(sbbox[1], sbbox[3])) +
  scale_y_continuous(limits = c(sbbox[2], sbbox[4])) +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) 

# That is cool, but I would search for a better color for the lettering.

# How about a bike ride?

# - I was riding my bike one day with a my phone and downloaded the GPS readings at short intervals.

# - We can plot the route like this:
  
#bike <- read.csv("data/bike-ride.csv")
#bike <- read.csv("bike-ride.csv")
#head(bike)
#>         lon      lat elevation                 time
#> 1 -122.0646 36.95144      15.8 2011-12-08T19:37:56Z
#> 2 -122.0646 36.95191      15.5 2011-12-08T19:37:59Z
#> 3 -122.0645 36.95201      15.4 2011-12-08T19:38:04Z
#> 4 -122.0645 36.95218      15.5 2011-12-08T19:38:07Z
#> 5 -122.0643 36.95224      15.7 2011-12-08T19:38:10Z
#> 6 -122.0642 36.95233      15.8 2011-12-08T19:38:13Z


#bikemap1 <- get_map(location = c(-122.080954, 36.971709), maptype = "terrain", source = "google", zoom = 14)
map1 <- get_map(location = ll_means, maptype = "satellite", source = "google", zoom = 16)

#> Map from URL : http://maps.googleapis.com/maps/api/staticmap?center=36.971709,-122.080954&zoom=14&size=640x640&scale=2&maptype=terrain&language=en-EN&sensor=false
#ggmap(bikemap1) + 
#  geom_path(data = bike, aes(color = elevation), size = 3, lineend = "round") + 
#  scale_color_gradientn(colours = rainbow(7), breaks = seq(25, 200, by = 25))

ggmap(map1) + 
  #geom_path(data = HA, aes(x = lat, y = lon, color = a), size = 1, lineend = "round") + 
  geom_path(data = HA, aes(x = lon, y = lat, color = pro), size = 1) +
  scale_x_continuous(limits = c(sbbox[1], sbbox[3])) +
  scale_y_continuous(limits = c(sbbox[2], sbbox[4])) +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) 

# - See how we have mapped elevation to the color of the path using our rainbow colors again.

# - Note that getting the right zoom and position for the map is sort of trial and error. You can go to google maps to figure out where the center should be (right click and choose "What's here?" to get the lat-long of any point. )

# - The make_bbox function has never really worked for me.

# Fish sampling locations

# For this, I have whittled down some stuff in the coded wire tag data base to georeferenced marine locations in British Columbia where at least one Chinook salmon was recovered in between 2000 and 2012 inclusive. To see how I did all that you can check out this

# Let's have a look at the data:
  
#bc <- readRDS("data/bc_sites.rds")
bc <- readRDS("bc_sites.rds")

# look at some of it:
bc %>% select(state_or_province:sub_location, longitude, latitude)
#> Source: local data frame [1,113 x 9]
#> 
#>    state_or_province water_type sector region area location sub_location
#> 1                  2          M      S     22 016   THOR IS           01
#> 2                  2          M      N     26 012   MITC BY           18
#> 3                  2          M      S     22 015   HARW IS           02
#> 4                  2          M      N     26 006   HOPK PT           01
#> 5                  2          M      S     23 017   TENT IS           06
#> 6                  2          M      S     28 23A   NAHM BY           02
#> 7                  2          M      N     26 006   GIL IS            06
#> 8                  2          M      S     27 024   CLEL IS           06
#> 9                  2          M      S     27 23B   SAND IS           04
#> 10                 2          M      N     26 012   DUVA IS           16
#> ..               ...        ...    ...    ...  ...      ...          ...
#> Variables not shown: longitude (dbl), latitude (dbl)

# So, we have 1,113 points to play with.

# What do we hope to learn?

# - These locations in BC are hierarchically structured. I am basically interested in how close together sites in the same "region" or "area" or "sector" are, and pondering whether it is OK to aggregate fish recoveries at a certain level for the purposes of getting a better overall estimate of the proportion of fish from different hatcheries in these areas.

# - So, pretty simple stuff. I just want to plot these points on a map, and paint them a different color according to their sector, region, area, etc.

# - Let's just enumerate things first, using dplyr:
  
bc %>% group_by(sector, region, area) %>% tally()
#> Source: local data frame [42 x 4]
#> Groups: sector, region
#> 
#>    sector region area   n
#> 1             48 008    1
#> 2             48 028    1
#> 3             48 311    1
#> 4       N     25 001   33
#> 5       N     25 003   15
#> 6       N     25 004   44
#> 7       N     25 02E    2
#> 8       N     25 02W   34
#> 9       N     26 006   28
#> 10      N     26 007   23
#> 11      N     26 008   10
#> 12      N     26 009   27
#> 13      N     26 010    3
#> 14      N     26 011   11
#> 15      N     26 012   72
#> 16      S     22 013   67
#> 17      S     22 014   58
#> 18      S     22 015   34
#> 19      S     22 016   32
#> 20      S     23 017   53
#> 21      S     23 018   27
#> 22      S     23 028   30
#> 23      S     23 029   14
#> 24      S     23 19A   12
#> 25      S     24 020   44
#> 26      S     24 19B   49
#> 27      S     27 021    4
#> 28      S     27 022    1
#> 29      S     27 023    2
#> 30      S     27 024   38
#> 31      S     27 025   58
#> 32      S     27 026   11
#> 33      S     27 027   23
#> 34      S     27 23B  109
#> 35      S     27 P025   1
#> 36      S     28 23A   23
#> 37      S     61 013   49
#> 38      S     62 014   29
#> 39      S     62 015   17
#> 40      S     62 016   20
#> 41      S     AF 23A    2
#> 42      S     AF SMRV   1

# That looks good. It appears like we could probably color code over the whole area down to region, and then down to area within subregions.

# Makin' a map.

# - Let us try again to use make_bbox() to see if it will work better when used on a large scale.

# compute the bounding box
#bc_bbox <- make_bbox(lat = latitude, lon = longitude, data = bc)
bc_bbox <- make_bbox(lat = lat, lon = lon, data = HA)
bc_bbox
#>       left     bottom      right        top 
#> -133.63297   47.92497 -122.33652   55.80833

# grab the maps from google
#bc_big <- get_map(location = bc_bbox, source = "google", maptype = "terrain") 
#bc_big <- get_map(location = bc_bbox, source = "google", maptype = "satellite") 
bc_big <- get_map(location = ll_means, source = "google", maptype = "satellite", zoom = 16) 
#> Warning: bounding box given to google - spatial extent only approximate.
#> converting bounding box to center/zoom specification. (experimental)
#> Map from URL : http://maps.googleapis.com/maps/api/staticmap?center=51.86665,-127.98475&zoom=6&size=640x640&scale=2&maptype=terrain&language=en-EN&sensor=false

# plot the points and color them by sector
#ggmap(bc_big) + 
#  geom_point(data = bc, mapping = aes(x = longitude, y = latitude, color = sector))

ggmap(bc_big)

ggmap(bc_big) + 
  geom_point(data = HA, mapping = aes(x = lon, y = lat, color = pro)) +
  scale_x_continuous(limits = c(bc_bbox[1], bc_bbox[3])) +
  scale_y_continuous(limits = c(bc_bbox[2], bc_bbox[4])) +
  scale_colour_gradientn(colours = matlab.like(64),
                         guide = guide_colorbar(barwidth = 1, barheight = 20)) 

# Cool! That was about as easy as could be. North is in the north, south is in the south, and the three reddish points are clearly aberrant ones at the mouths of rivers.

# Coloring it by region

# - We should be able to color these all by region to some extent (it might get overwhelming), but let us have a go with it.

# - Notice that region names are unique overall (not just within N or S) so we can just color by region name.

ggmap(bc_big) + 
  geom_point(data = bc, mapping = aes(x = longitude, y = latitude, color = region))

# - Once again that was dirt easy, though at this scale with all the different regions, it is hard to resolve all the colors.

# Zooming in on each region and coloring by area

# - It is time to really put this thing through its paces. (Keeping in mind that make_bbox() might fail.)

# - I want to make series of maps. One for each region, in which the the areas in that region are colored differently.

# - How? Let's make a function: you pass it the region and it makes the plot.

# - Keep in mind that there are no factors in this data frame so we don't have to worry about dropping levels, etc.

region_plot <- function(MyRegion) {
  tmp <- bc %>% filter(region == MyRegion)
  bbox <- make_bbox(lon = longitude, lat = latitude, data = tmp)
  mymap <- get_map(location = bbox, source = "google", maptype = "terrain")
  # now we want to count up how many areas there are
  NumAreas <- tmp %>% summarise(n_distinct(area))
  NumPoints <- nrow(tmp)
  
  the_map <- ggmap(mymap) +
    geom_point(data = tmp, mapping = aes(x = longitude, y = latitude), size = 4, color = "black") +
    geom_point(data = tmp, mapping = aes(x = longitude, y = latitude, color = area), size = 3) +
    ggtitle(
      paste("BC Region: ", MyRegion, " with ", NumPoints, " locations in ", NumAreas, " area(s)", sep = "")
    )
  
  ggsave(paste("bc_region", MyRegion, ".pdf", sep = ""), the_map, width = 9, height = 9)
}

# So, with that function we just need to cycle over the regions and make all those plots.

# Note that I am saving them to PDFs because it is no fun to make a web page with all of those in there.

dump <- lapply(unique(bc$region), region_plot)
