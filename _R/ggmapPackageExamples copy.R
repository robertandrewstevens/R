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

# crime: Crime data
# Lightly cleaned Houston crime from January 2010 to August 2010 geocoded with Google Maps
str(crime)


# distQueryCheck: Check Google Maps Distance Matrix API query limit
distQueryCheck()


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


# geocodeQueryCheck:  Check Google Geocoding API query limit
geocodeQueryCheck()


# geom_leg:  Single line segments with rounded ends 
(legs_df <- route("marrs mclean science, baylor university", 
                  "220 south 3rd street, waco, tx 76701",
                  alternatives = TRUE))

library(grDevices)
options("device")$device(width = 11.65, height = 4.17) 
# Error: attempt to apply non-function

qmap("424 clay avenue, waco, tx", zoom = 16, maprange = TRUE, maptype = "satellite", 
  base_layer = ggplot(aes(x = startLon, y = startLat), data = legs_df)) +
	geom_segment(aes(x = startLon, y = startLat, xend = endLon, yend = endLat, colour = route), alpha = 3/4, 
    size = 3, data = legs_df) +
	scale_x_continuous(breaks = pretty(c(-97.1325,-97.119),4), lim = c(-97.1325,-97.119)) +
	facet_wrap(~ route) + 
  theme_bw() +
	labs(x = "Longitude", y = "Latitude", colour = "Routes")

qmap("424 clay avenue, waco, tx", zoom = 16, maprange = TRUE, maptype = "satellite", 
  base_layer = ggplot(aes(x = startLon, y = startLat), data = legs_df)) +
	geom_leg(aes(x = startLon, y = startLat, xend = endLon, yend = endLat, colour = route), alpha = 3/4, 
    size = 2, data = legs_df) +
	scale_x_continuous(breaks = pretty(c(-97.1325,-97.119), 4), lim = c(-97.1325,-97.119)) + 
	facet_wrap( ~ route) + 
  theme_bw() + 
	labs(x = "Longitude", y = "Latitude", colour = "Routes")


# get_cloudmademap:  Get a CloudMade map
# get_cloudmademap accesses a tile server for Stamen Maps and 
# downloads/stiches map tiles/formats a map image.

# in what follows, enter your own api key
api_key <- "a71d0331a0da4d1a8e9f7cc0cd072349"

map <- get_cloudmademap(api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 997, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 31643, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 31408, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 15434, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 9203, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 53428, api_key = api_key)
ggmap(map)

map <- get_cloudmademap(maptype = 15153, api_key = api_key)
ggmap(map)
map <- get_cloudmademap(maptype = 7877, api_key = api_key)
ggmap(map)


# get_googlemap:  Get a Google Map
get_googlemap(urlonly = TRUE)

# get_googlemap has several argument checks
get_googlemap(zoom = 13.5) # Error: zoom must be a whole number between 1 and 21
get_googlemap(zoom = 14)
get_googlemap(scale = 3) # Error: scale %in% c(1, 2, 4) is not TRUE
get_googlemap(scale = 4) 
get_googlemap(center = c(-30, -110))
# Error: latitude of center must be between -90 and 90 degrees. 
# note ggmap uses lon/lat, not lat/lon.
get_googlemap(center = c(-30, -90))
# Error in data.frame(ll.lat = ll[1], ll.lon = ll[2], ur.lat = ur[1], ur.lon = ur[2]) : 
# arguments imply differing number of rows: 0, 1

# markers and paths are easy to access
d <- function(x = -95.36, y = 29.76, n, r, a){ 
  round(data.frame(lon = jitter(rep(x, n), amount = a), lat = jitter(rep(y,n), 
    amount = a)), digits = r)
}

df <- d(n = 50, r = 3, a = 0.3)
map <- get_googlemap(markers = df, path = df, , scale = 2)
ggmap(map)

ggmap(map, fullpage = TRUE) +
	geom_point(aes(x = lon, y = lat), data = df, size = 3, colour = "black") +
	geom_path(aes(x = lon, y = lat), data = df)

gc <- geocode("waco, texas")
center <- as.numeric(gc)
ggmap(get_googlemap(center = center, color = "bw", scale = 2), fullpage = T)

# the scale argument can be seen in the following
# (make your graphics device as large as possible)
ggmap(get_googlemap(center, scale = 1), fullpage = TRUE) # pixelated
ggmap(get_googlemap(center, scale = 2), fullpage = TRUE) # fine


# get_map:  Grab a map
# get_map is a smart function which queries the Google Maps, OpenStreetMap, or
# Stamen Maps server for a map at a certain location at a certain spatial zoom.
# It is a wrapper for get_googlemap, get_openstreetmap, get_stamenmap, and 
# get_cloudmademap functions.

map <- get_map()
ggmap(map, fullpage = TRUE)

map <- get_map(maptype = "roadmap")
ggmap(map, fullpage = TRUE)

map <- get_map(maptype = "hybrid")
ggmap(map, fullpage = TRUE)

map <- get_map(maptype = "satellite")
ggmap(map, fullpage = TRUE)

map <- get_map(source = "osm") # Error: map grabbing failed - see details in ?get_openstreetmap.
ggmap(map, fullpage = TRUE)

map <- get_map(source = "stamen")
ggmap(map, fullpage = TRUE)

map <- get_map(source = "stamen", maptype = "watercolor")
ggmap(map, fullpage = TRUE)

map <- get_map(source = "stamen", maptype = "toner")
ggmap(map, fullpage = TRUE)

map <- get_map(location = "texas", zoom = 6, source = "stamen")
ggmap(map, fullpage = TRUE)

map <- get_map(location = "united states", zoom = 4, source = "stamen")
ggmap(map, fullpage = TRUE)

api_key <- "a71d0331a0da4d1a8e9f7cc0cd072349"
map <- get_map(location = "baylor university", source = "cloudmade", maptype = 53428,
               api_key = api_key, zoom = 14)
ggmap(map, fullpage = TRUE)


# get_openstreetmap:  accesses a tile server for OpenStreetMap and downloads/formats
# a map image.

osm <- get_openstreetmap() # Error: map grabbing failed - see details in ?get_openstreetmap.
ggmap(osm)


# get_stamenmap:  accesses a tile server for Stamen Maps and downloads/stiches map 
# tiles/formats a map image.

gc <- geocode("duncan hall, rice university")
google <- get_googlemap("rice university", zoom = 15)
ggmap(google) + geom_point(aes(x = lon, y = lat), data = gc, colour = "red", size = 2)

bbox <- as.numeric(attr(google, "bb"))[c(2,1,4,3)]
names(bbox) <- c("left", "bottom", "right", "top")
stamen <- get_stamenmap(bbox, zoom = 15)
ggmap(stamen) + geom_point(aes(x = lon, y = lat), data = gc, colour = "red", size = 2)

osm <- get_openstreetmap(bbox, scale = OSM_scale_lookup(15)) # Error: map grabbing failed - see details in ?get_openstreetmap.
ggmap(osm) + geom_point(aes(x = lon, y = lat), data = gc, colour = "red", size = 2)

ggmap(get_stamenmap(bbox, zoom = 15, maptype = "watercolor")) + 
  geom_point(aes(x = lon, y = lat), data = gc, colour = "red", size = 2)

ggmap(get_stamenmap(bbox, zoom = 15, maptype = "toner")) + 
  geom_point(aes(x = lon, y = lat), data = gc, colour = "red", size = 2)


# ggimage:  Plot an image using ggplot2

img <- matrix(1:16, 4, 4)
image(img)
ggimage(t(img[, 4:1]), fullpage = FALSE, scale_axes = TRUE)
ggimage(t(img[, 4:1]), fullpage = FALSE)

data(hadley)
ggimage(hadley)
ggimage(hadley, coord_equal = FALSE)

x <- seq(1, 438, 15)
n <- length(x)
df <- data.frame(x = x, y = -(120*(scale((x - 219)^3 - 25000*x) + rnorm(n)/2 - 3)))
qplot(x, y, data = df, geom = c("smooth", "point"))
ggimage(hadley, fullpage = FALSE) + 
  geom_smooth(aes(x = x, y = y), fill = I("gray60"), data = df, colour = I("green"), 
    size = I(1)) +
	geom_point(aes(x = x, y = y), data = df, colour = I("green"), size = I(3), 
    fill = NA)


# gglocator:  Locator for ggplots.

df <- expand.grid(x = 0:-5, y = 0:-5)
(p <- qplot(x, y, data = df) +
   annotate(geom = "point", x = -2, y = -2, colour = "red"))
gglocator()

p +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0))
gglocator(1, xexpand = c(0,0), yexpand = c(0,0))


# ggmap:  Plot a ggmap object
# Plots the raster object produced by get_map.

# extents and legends
hdf <- get_map()
ggmap(hdf, extent = "normal")
ggmap(hdf) # extent = "panel", note qmap defaults to extent = "device"
ggmap(hdf, extent = "device")

require(MASS)
mu <- c(-95.3632715, 29.7632836)
nDataSets <- sample(4:10,1)
chkpts <- NULL
for(k in 1:nDataSets) {
       a <- rnorm(2)
       b <- rnorm(2)
       si <- 1/3000 * (outer(a, a) + outer(b, b))
       chkpts <- rbind(chkpts, cbind(mvrnorm(rpois(1,50), jitter(mu, 0.01), si), k))
}
chkpts <- data.frame(chkpts)
names(chkpts) <- c("lon", "lat", "class")
chkpts$class <- factor(chkpts$class)
qplot(lon, lat, data = chkpts, colour = class)

ggmap(hdf, extent = "normal") + 
  geom_point(aes(x = lon, y = lat, colour = class), data = chkpts, alpha = 0.5)

ggmap(hdf) + 
  geom_point(aes(x = lon, y = lat, colour = class), data = chkpts, alpha = 0.5)

ggmap(hdf, extent = "device") + 
  geom_point(aes(x = lon, y = lat, colour = class), data = chkpts, alpha = 0.5)

theme_set(theme_bw())
ggmap(hdf, extent = "device") + 
  geom_point(aes(x = lon, y = lat, colour = class), data = chkpts, alpha = 0.5)

ggmap(hdf, extent = "device", legend = "topleft") + geom_point(aes(x = lon, y = lat, colour = class), data = chkpts, alpha = .5)

# maprange

hdf <- get_map()
mu <- c(-95.3632715, 29.7632836)
points <- data.frame(mvrnorm(1000, mu = mu, diag(c(0.1, 0.1))))
names(points) <- c("lon", "lat")
points$class <- sample(c("a", "b"), 1000, replace = TRUE)

ggmap(hdf) + 
  geom_point(data = points) # maprange built into extent = panel, device
ggmap(hdf) + 
  geom_point(aes(colour = class), data = points)

ggmap(hdf, extent = "normal") + 
  geom_point(data = points)

# note that the following is not the same as extent = panel
ggmap(hdf, extent = "normal", maprange = TRUE) + 
  geom_point(data = points)

# and if you need your data to run off on a extent = device (legend included)
ggmap(hdf, extent = "normal", maprange = TRUE) + 
  geom_point(aes(colour = class), data = points) + 
  theme_nothing() + 
  opts(legend.position = "right")

# cool examples

# contour overlay
ggmap(get_map(maptype = "satellite"), extent = "device") + 
  stat_density2d(aes(x = lon, y = lat, colour = class), data = chkpts, bins = 5)

# adding additional content
library(grid)
baylor <- get_map("baylor university", zoom = 15, maptype = "satellite")
ggmap(baylor)

# use gglocator to find lon/lat’s of interest
(clicks <- clicks <- gglocator(2) )
expand.grid(lon = clicks$lon, lat = clicks$lat)

ggmap(baylor) + 
  theme_bw() + 
	annotate("rect", xmin = -97.11920, ymin = 31.5439, xmax =- 97.101, ymax = 31.5452,
           fill = I("black"), alpha = I(3/4)) + 
	annotate("segment", x = -97.110, xend = -97.11920, y = 31.5450, yend = 31.5482, 
           colour=I("red"), arrow = arrow(length=unit(0.3,"cm")), size = 1.5) + 
	annotate("text", x = -97.110, y = 31.5445, 
           label = "Department of Statistical Science", colour = I("red"), size = 6) + 
	labs(x = "Longitude", y = "Latitude") + 
  opts(title = "Baylor University")

baylor <- get_map("baylor university", zoom = 16, maptype = "satellite")

ggmap(baylor, extent = "device") + 
	annotate("rect", xmin = -97.1164, ymin = 31.5441, xmax = -97.1087, ymax = 31.5449, 
           fill = I("black"), alpha = I(3/4)) + 
	annotate("segment", x = -97.1125, xend = -97.11920, y = 31.5449, yend = 31.5482,
           colour = I("red"), arrow = arrow(length = unit(0.4, "cm")), size = 1.5) + 
	annotate("text", x = -97.1125, y = 31.5445, 
           label = "Department of Statistical Science", colour = I("red"), size = 6)

# a shapefile like layer
data(zips)

ggmap(get_map(maptype = "satellite", zoom = 8), extent = "device") + 
	geom_polygon(aes(x = lon, y = lat, group = plotOrder), data = zips, colour = NA, 
               fill = "red", alpha = 0.2) + 
	geom_path(aes(x = lon, y = lat, group = plotOrder), data = zips, colour = "white",
            alpha = 0.4, size = 0.4)

library(plyr)
zipsLabels <- ddply(zips, .(zip), function(df) {
  df[1, c("area", "perimeter", "zip", "lonCent", "latCent")]
})
ggmap(get_map(maptype = "satellite", zoom = 9), extent = "device", legend = "none", 
      darken = 0.5) + 
	geom_text(aes(x = lonCent, y = latCent, label = zip, size = area), 
      data = zipsLabels, colour = I("red")) + scale_size(range = c(1.5, 6))

# crime data example

# only violent crimes
violent_crimes <- subset(crime,
       offense != "auto theft" &
       offense != "theft" &
       offense != "burglary"
)

# rank violent crimes
violent_crimes$offense <- factor(violent_crimes$offense, 
                                 levels = c("robbery", "aggravated assault", "rape", 
                                            "murder"))

# restrict to downtown
violent_crimes <- subset(violent_crimes,
                         -95.39681 <= lon & lon <= -95.34188 & 
                          29.73631 <= lat & lat <= 29.78400)

# get map and bounding box
theme_set(theme_bw(16))
HoustonMap <- qmap("houston", zoom = 14, color = "bw", extent = "device", 
                   legend = "topleft")

# the bubble chart
library(grid)
HoustonMap + 
  geom_point(aes(x = lon, y = lat, colour = offense, size = offense), 
    data = violent_crimes) + 
	scale_colour_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder")) + 
	scale_size_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder"), range = c(1.75,6)) + 
	guides(size = guide_legend(override.aes = list(size = 6))) + 
	opts(legend.key.size = unit(1.8, "lines"), 
    legend.title = theme_text(size = 16, face = "bold"), 
    legend.text = theme_text(size = 14)) + 
	labs(colour = "Offense", size = "Offense")

# a contour plot
HoustonMap + 
  stat_density2d(aes(x = lon, y = lat, colour = offense), size = 3, bins = 2, 
    alpha = 3/4, data = violent_crimes) + 
	scale_colour_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder")) + 
	opts(legend.text = theme_text(size = 15, vjust = 0.5), 
    legend.title = theme_text(size = 15, face = "bold"), 
    legend.key.size = unit(1.8, "lines"))

# a filled contour plot...
HoustonMap + 
  stat_bin2d(aes(x = lon, y = lat, colour = offense, fill = offense), size = 0.5, 
    bins = 30, alpha = 2/4, data = violent_crimes) + 
	scale_colour_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder"), guide = FALSE) + 
	scale_fill_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder")) + 
	opts(legend.text = theme_text(size = 15, vjust = 0.5), 
    legend.title = theme_text(size = 15, face = "bold"), 
    legend.key.size = unit(1.8, "lines"))

# ... with hexagonal bins
library(hexbin)
HoustonMap + 
  stat_binhex(aes(x = lon, y = lat, colour = offense, fill = offense), size = 0.5, 
    binwidth = c(0.00225, 0.00225), alpha = 2/4, data = violent_crimes) + 
	scale_colour_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder"), guide = FALSE) + 
	scale_fill_discrete("Offense", 
    labels = c("Robery", "Aggravated Assault", "Rape", "Murder")) + 
	opts(legend.text = theme_text(size = 15, vjust = 0.5), 
    legend.title = theme_text(size = 15, face = "bold"), 
    legend.key.size = unit(1.8, "lines"))

# changing gears (get a color map)
houston <- get_map("houston", zoom = 14)
HoustonMap <- ggmap(houston, extent = "device", legend = "topleft")

# a filled contour plot...
HoustonMap + 
  stat_density2d(aes(x = lon, y = lat, fill = ..level.., alpha = ..level..), size = 2,
    bins = 4, data = violent_crimes, geom = "polygon") +
	scale_fill_gradient("Violent\nCrime\nDensity") + 
  scale_alpha(range = c(0.4, 0.75), guide = FALSE) + 
  guides(fill = guide_colorbar(barwidth = 1.5, barheight = 10))

# ... with an insert
overlay <- stat_density2d(aes(x = lon, y = lat, fill = ..level.., alpha = ..level..), 
                          bins = 4, geom = "polygon", data = violent_crimes)

HoustonMap + 
  stat_density2d(aes(x = lon, y = lat, fill = ..level.., alpha = ..level..), bins = 4, 
    geom = "polygon", data = violent_crimes) + 
	scale_fill_gradient("Violent\nCrime\nDensity") + 
	scale_alpha(range = c(0.4, 0.75), guide = FALSE) + 
	guides(fill = guide_colorbar(barwidth = 1.5, barheight = 10)) + 
	inset(grob = ggplotGrob(ggplot() + 
		overlay + 
		scale_fill_gradient("Violent\nCrime\nDensity") + 
		scale_alpha(range = c(.4, .75), guide = FALSE) + 
		theme_inset()
	), 
	xmin = attr(houston, "bb")$ll.lon + 
    (7/10) * (attr(houston, "bb")$ur.lon - attr(houston, "bb")$ll.lon), 
  xmax = Inf, 
	ymin = -Inf, 
  ymax = attr(houston, "bb")$ll.lat + 
    (3/10) * (attr(houston, "bb")$ur.lat - attr(houston, "bb")$ll.lat
	)
)

# more examples

# you can layer anything on top of the maps (even meaningless stuff)
df <- data.frame(
	lon = rep(seq(-95.39, -95.35, length.out = 8), each = 20),
	lat = sapply(rep(seq(29.74, 29.78, length.out = 8), each = 20), 
	function(x) rnorm(1, x, 0.002)), 
	class = rep(letters[1:8], 
	each = 20))

qplot(lon, lat, data = df, geom = "boxplot", fill = class)

HoustonMap + 
  geom_boxplot(aes(x = lon, y = lat, fill = class), data = df)

## the base_layer argument - faceting

df <- data.frame(x = rnorm(1000, -95.36258, 0.2), y = rnorm(1000, 29.76196, 0.2))

# no apparent change because ggmap sets maprange = TRUE with extent = '’panel'
ggmap(get_map(), base_layer = ggplot(aes(x = x, y = y), data = df)) + 
  geom_point(colour = "red")

# ... but there is a difference
ggmap(get_map(), base_layer = ggplot(aes(x = x, y = y), data = df), extent = "normal") + 
  geom_point(colour = "red")

# maprange can fix it (so can extent = ’panel’)
ggmap(get_map(), maprange = TRUE, extent = "normal", 
      base_layer = ggplot(aes(x = x, y = y), data = df)) + 
  geom_point(colour = "red")

# base_layer makes faceting possible
df <- data.frame(x = rnorm(10*100, -95.36258, 0.075), 
                 y = rnorm(10*100,  29.76196, 0.075), 
                 year = rep(paste("year",format(1:10)), each = 100))

ggmap(get_map(), base_layer = ggplot(aes(x = x, y = y), data = df)) + 
  geom_point() + 
  facet_wrap(~ year)

ggmap(get_map(), base_layer = ggplot(aes(x = x, y = y), data = df), extent = "device") + 
  geom_point() + 
  facet_wrap(~ year)

# neat faceting examples

# simulated example
df <- data.frame(x = rnorm(10*100, -95.36258, 0.05), 
                 y = rnorm(10*100,  29.76196, 0.05), 
                 year = rep(paste("year", format(1:10)), each = 100))

for(k in 0:9) {
  df$x[1:100 + 100*k] <- df$x[1:100 + 100*k] + sqrt(0.05)*cos(2*pi*k/10)
  df$y[1:100 + 100*k] <- df$y[1:100 + 100*k] + sqrt(0.05)*sin(2*pi*k/10)
}

options("device")$device(width = 10.93, height = 7.47) # Error: attempt to apply non-function
ggmap(get_map(), base_layer = ggplot(aes(x = x, y = y), data = df)) + 
	stat_density2d(aes(fill = ..level.., alpha = ..level..), bins = 4, geom = "polygon") + 
	scale_fill_gradient2(low = "white", mid = "orange", high = "red", midpoint = 10) + 
  scale_alpha(range = c(.2, .75), guide = FALSE) + 
  facet_wrap(~ year)

# crime example by month
levels(violent_crimes$month) <- paste(toupper(substr(levels(violent_crimes$month), 1, 1)), 
                                      substr(levels(violent_crimes$month), 2, 20), 
                                      sep = "")

houston <- get_map(location = "houston", zoom = 14, source = "osm", color = "bw")
# Error: map grabbing failed - see details in ?get_openstreetmap.
HoustonMap <- ggmap(houston, base_layer = ggplot(aes(x = lon, y = lat), 
                    data = violent_crimes))

HoustonMap + 
  stat_density2d(aes(x = lon, y = lat, fill = ..level.., alpha = ..level..), 
    bins = I(5), geom = "polygon", data = violent_crimes) + 
	scale_fill_gradient2("Violent\nCrime\nDensity", low = "white", mid = "orange", 
    high = "red", midpoint = 500) + 
  labs(x = "Longitude", y = "Latitude") + 
	facet_wrap(~ month) + 
  scale_alpha(range = c(0.2, 0.55), guide = FALSE) + 
  opts(title = "Violent Crime Contour Map of Downtown Houston by Month") + 
	guides(fill = guide_colorbar(barwidth = 1.5, barheight = 10))

## distances example

origin <- "marrs mclean science, baylor university"
gc_origin <- geocode(origin)
destinations <- data.frame(
	place = c(
		"Administration", 
		"Baseball Stadium", 
		"Basketball Arena", 
		"Salvation Army", 
		"HEB Grocery", 
		"Cafe Cappuccino", 
		"Ninfa’s Mexican", 
		"Dr Pepper Museum", 
		"Buzzard Billy’s", 
		"Mayborn Museum",
		"Flea Market"),
	address = c(
		"pat neff hall, baylor university", 
		"baylor ballpark", 
		"ferrell center", 
		"1225 interstate 35 s, waco, tx", 
		"1102 speight avenue, waco, tx", 
		"100 n 6th st # 100, waco, tx", 
		"220 south 3rd street, waco, tx", 
		"300 south 5th street, waco, tx", 
		"100 north jack kultgen expressway, waco, tx", 
		"1300 south university parks drive, waco, tx", 
		"2112 state loop 491, waco, tx"), 
	stringsAsFactors = FALSE)
gc_dests <- geocode(destinations$address)
(dist <- mapdist(origin, destinations$address, mode = "bicycling"))

dist <- within(dist, {
       place = destinations$place
       fromlon = gc_origin$lon
       fromlat = gc_origin$lat
       tolon = gc_dests$lon
       tolat = gc_dests$lat
})

dist$minutes <- cut(dist$minutes, c(0,3,5,7,10,Inf), 
                    labels = c("0-3", "3-5", "5-7", "7-10", "10+"))

library(scales)
qmap("baylor university", zoom = 14, legend = "bottomright", 
     base_layer = ggplot(aes(x = lon, y = lat), data = gc_origin)) + 
	geom_rect(aes(x = tolon, y = tolat, 
    xmin = tolon - 0.00028*nchar(place), xmax = tolon + 0.00028*nchar(place), 
		ymin = tolat - 0.0005, ymax = tolat + 0.0005, 
    fill = minutes, colour = "black"), 
    alpha = 0.7, data = dist) + 
	geom_text(aes(x = tolon, y = tolat, label = place, colour = "white"), size = 3, 
    data = dist) + 
	geom_rect(aes(xmin = lon - 0.004, xmax = lon + 0.004, 
                ymin = lat - 0.00075, ymax = lat + 0.00075, 
                colour = "black"), alpha = 0.5, fill = I("green"), data = gc_origin) + 
	geom_text(aes(x = lon, y = lat, label = "My Office", colour = "black"), size = 5) + 
	scale_fill_manual("Minutes\nAway\nby Bike", 
    values = colorRampPalette(c(muted("green"), "blue", "red"))(5)) + 
	scale_colour_identity(guide = "none") + 
  opts(legend.direction = "horizontal", legend.key.size = unit(2, "lines")) + 
	guides(fill = guide_legend(title.theme = theme_text(size = 16, face = "bold", 
    colour = "black"), label.theme = theme_text(size = 14, colour = "black"), 
    label.position = "bottom", override.aes = list(alpha = 1)))
# Error in element_grob.element_text(title.theme, label = guide$title, hjust = title.hjust,  : 
# Text element requires non-NULL value for 'angle'.

# darken argument

ggmap(get_map())
ggmap(get_map(), darken = 0.5)
ggmap(get_map(), darken = c(0.5, "white"))
ggmap(get_map(), darken = c(0.5, "red")) # why?


# legs2route:  Convert a leg-structured route to a route-structured route

(legs_df <- route("houston", "galveston"))
legs2route(legs_df)

(legs_df <- route("marrs mclean science, baylor university", 
                  "220 south 3rd street, waco, tx 76701", # ninfa's
                  alternatives = TRUE))
legs2route(legs_df)

from <- "houson, texas"
to <- "waco, texas"
legs_df <- route(from, to)

qmap("college station, texas", zoom = 8) + 
  geom_segment(aes(x = startLon, y = startLat, xend = endLon, yend = endLat), 
    colour = "red", size = 1.5, data = legs_df)
# notice boxy ends

qmap("college station, texas", zoom = 8) + 
  geom_leg(aes(x = startLon, y = startLat, xend = endLon, yend = endLat), 
    colour = "red", size = 1.5, data = legs_df)
# notice overshooting ends

route_df <- legs2route(legs_df)
qmap("college station, texas", zoom = 8) + 
  geom_path(aes(x = lon, y = lat), colour = "red", size = 1.5, data = route_df, 
    lineend = "round")


# LonLat2XY:  Convert a lon/lat coordinate to a tile coordinate

gc <- geocode("baylor university")
LonLat2XY(gc$lon, gc$lat, 10)


# make_bbox:  Compute a bounding box

make_bbox(lon, lat, data = crime)

(lon <- sample(crime$lon, 10))
(lat <- sample(crime$lat, 10))
make_bbox(lon, lat)
make_bbox(lon, lat, f = 0.10) # bigger box

# mapdist:  Compute map distances using Google

from <- c("houston, texas", "dallas")
to <- "waco, texas"
mapdist(from, to)
mapdist(from, to, mode = "bicycling")
mapdist(from, to, mode = "walking")

from <- c("houston", "houston", "dallas")
to <- c("waco, texas", "san antonio", "houston")
mapdist(from, to)

mapdist("the white house", "washington monument", mode = "walking")

# geographic coordinates are accepted as well
(wh <- as.numeric(geocode("the white house")))
(wm <- as.numeric(geocode("washington monument")))
mapdist(wh, wm, mode = "walking")
mapdist("the white house", wm, mode = "walking")

distQueryCheck()

# OSM_scale_lookup:  Look up OpenStreetMap scale for a given zoom level.

OSM_scale_lookup(zoom = 3)
OSM_scale_lookup(zoom = 10)

# Error in class(ggmap) : 'ggmap' is missing
ggmapplot(ggmap(zoom =  3, source = "osm", scale = 47500000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  4, source = "osm", scale = 32500000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  5, source = "osm", scale = 15000000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  6, source = "osm", scale = 10000000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  7, source = "osm", scale =  6000000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  8, source = "osm", scale =  2800000), fullpage = TRUE)
ggmapplot(ggmap(zoom =  9, source = "osm", scale =  1200000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 10, source = "osm", scale =   575000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 11, source = "osm", scale =   220000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 12, source = "osm", scale =   110000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 13, source = "osm", scale =    70000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 14, source = "osm", scale =    31000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 15, source = "osm", scale =    15000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 16, source = "osm", scale =     7500), fullpage = TRUE)
ggmapplot(ggmap(zoom = 17, source = "osm", scale =     4000), fullpage = TRUE)
ggmapplot(ggmap(zoom = 18, source = "osm", scale =     2500), fullpage = TRUE)
ggmapplot(ggmap(zoom = 19, source = "osm", scale =     1750), fullpage = TRUE)
ggmapplot(ggmap(zoom = 20, source = "osm", scale =     1000), fullpage = TRUE)

# the USA
lonR <- c(1.01, 0.99)*c(-124.73, -66.95)
latR <- c(0.99, 1.01)*c(  24.52,  49.38)
qmap(lonR = lonR, latR = latR, source = "osm", scale = 325E5)
# Error: map grabbing failed - see details in ?get_openstreetmap.


# qmap:  Quick map plot

qmap(location = "baylor university")
qmap(location = "baylor university", zoom = 14)

qmap(location = "baylor university", zoom = 14, source = "osm")
# Error: map grabbing failed - see details in ?get_openstreetmap.

qmap(location = "baylor university", zoom = 14, source = "osm", scale = 20000)
# Error: map grabbing failed - see details in ?get_openstreetmap.

qmap(location = "baylor university", zoom = 14, maptype = "satellite")
qmap(location = "baylor university", zoom = 14, maptype = "hybrid")
qmap(location = "baylor university", zoom = 14, maptype = "toner", source = "stamen")
qmap(location = "baylor university", zoom = 14, maptype = "watercolor", source = "stamen")


api_key <- "a71d0331a0da4d1a8e9f7cc0cd072349"’
qmap(location = "baylor university", zoom = 14, maptype = 15434, source = "cloudmade",
     api_key = api_key)

wh <- geocode("the white house")
qmap("the white house", maprange = TRUE, base_layer = ggplot(aes(x = lon, y = lat), 
  data = wh)) + 
  geom_point()


# qmplot:  Quick map plot

qmplot(lon, lat, data = crime)

# only violent crimes
violent_crimes <- subset(crime,
       offense != "auto theft" &
       offense != "theft" &
       offense != "burglary"
)

# rank violent crimes
violent_crimes$offense <- 
  factor(violent_crimes$offense, 
    levels = c("robbery", "aggravated assault", "rape", "murder"))

# restrict to downtown
violent_crimes <- subset(violent_crimes, 
                         -95.39681 <= lon & lon <= -95.34188 & 
                          29.73631 <= lat & lat <= 29.78400)

theme_set(theme_bw())

qmplot(lon, lat, data = violent_crimes, colour = offense, darken = 0.5, 
  size = I(3.5), alpha = I(0.6), legend = "topleft")
qmplot(lon, lat, data = violent_crimes, geom = c("point", "density2d"))
qmplot(lon, lat, data = violent_crimes) + 
  facet_wrap(~ offense)
qmplot(lon, lat, data = violent_crimes, extent = "panel") + 
  facet_wrap(~ offense)
qmplot(lon, lat, data = violent_crimes, extent = "panel", colour = offense) + 
  facet_wrap(~ month)

# doesn’t quite work yet....
qmplot(long, lat, xend = long + delta_long, yend = lat + delta_lat, data = seals, 
  geom = "segment")

library(scales)
library(grid)
options("device")$device(width = 4.98, height = 5.97) # Error: attempt to apply non-function
qmplot(lon, lat, data = wind, size = I(0.5), alpha = I(0.5)) + 
  opts(title = "NOAA Wind Report Sites")

# thin down data set...
s <- seq(1, 227, 8)
thinwind <- subset(wind, 
                   lon %in% unique(wind$lon)[s] & 
                   lat %in% unique(wind$lat)[s])

# for some reason adding arrows to the following plot bugs
theme_set(theme_bw(18))
options("device")$device(width = 6.13, height = 7.04) # Error: attempt to apply non-function
qmplot(lon, lat, data = thinwind, geom = "tile", fill = spd, alpha = spd, 
  legend = "bottomleft") + 
  geom_leg(aes(xend = lon + delta_lon, yend = lat + delta_lat)) + 
	scale_fill_gradient2("Wind Speed\nand\nDirection", low = "green", 
    mid = muted("green"), high = "red") + 
  scale_alpha("Wind Speed\nand\nDirection", range = c(0.1, 0.75)) + 
	guides(fill = guide_legend(), alpha = guide_legend())


# revgeocode:  Reverse geocode

(gc <- as.numeric(geocode("Baylor University")) )
revgeocode(gc)
revgeocode(gc, output = "more")
revgeocode(gc, output = "all")
geocodeQueryCheck()

# route:  Grab a route from Google

from <- "houson, texas"
to <- "waco, texas"
route_df <- route(from, to, structure = "route")
qmap("college station, texas", zoom = 8) + 
  geom_path(aes(x = lon, y = lat), colour = "red", size = 1.5, data = route_df, 
    lineend = "round")

qmap("college station, texas", zoom = 6) + 
  geom_path(aes(x = lon, y = lat), colour = "red", size = 1.5, data = route_df, 
    lineend = "round")

theme_set(theme_bw())
legs_df <- route(from, to, alternatives = TRUE)
p <- qplot(route, minutes, data = legs_df, geom = "bar", stat = "identity", 
  fill = factor(leg)) + 
  scale_fill_discrete(guide = "none") + 
	labs(x = "Route", y = "Time (Minutes)", fill = "Leg") + 
	opts(
		title = "Route Time by Leg", 
		plot.background = theme_rect(fill = "green"), 
		axis.text.x = theme_text(colour = "white"), 
		axis.title.x = theme_text(colour = "white"), 
		axis.text.y = theme_text(colour = "white"), 
		axis.title.y = theme_text(colour = "white", angle = 90), 
		plot.title = theme_text(colour = "white"))
p

route_df <- legs2route(legs_df)
options("device")$device(width = 7.56, height = 6.84) # Error: attempt to apply non-function
qmap("college station, texas", zoom = 8, maptype = "hybrid", fullpage = FALSE) + 
	geom_path(aes(x = lon, y = lat, colour = route), alpha = 3/4, size = 1.75, 
    data = route_df, lineend = "round") + 
	labs(x = "Longitude", y = "Latitude", colour = "Routes") + 
	opts(title = "Approximate Routes from Houston to Waco") + 
	ggmap:::annotation_custom(ggplotGrob(p), 
    xmin = -96.5, xmax = -94.5, ymin = 30.35, ymax = 32.2)

routeQueryCheck()

(legs_df <- route("marrs mclean science, baylor university", 
                  "220 south 3rd street, waco, tx 76701", # ninfas
                  alternatives = TRUE))

options("device")$device(width = 11.65, height = 4.17) # Error: attempt to apply non-function
qmap("424 clay avenue, waco, tx", zoom = 16, maprange = TRUE, maptype = "hybrid", 
  base_layer = ggplot(aes(x = startLon, y = startLat), data = legs_df)) + 
	geom_leg(aes(x = startLon, y = startLat, xend = endLon, yend = endLat, 
    colour = route), alpha = 3/4, size = 2, data = legs_df) + 
	scale_x_continuous(breaks = pretty(c(-97.1325, -97.119), 4), 
    lim = c(-97.1325, -97.119)) + 
	facet_wrap(~ route) + 
  theme_bw() + 
	labs(x = "Longitude", y = "Latitude", colour = "Routes")


# routeQueryCheck:  Check Google Maps Directions API query limit

routeQueryCheck()


# theme_inset:  Make a ggplot2 inset theme

library(ggplot2)

n <- 50
df <- expand.grid(x = 1:n,y = 1:n)[sample(n^2, 0.5*n^2), ]
qplot(x, y, data = df, geom = "tile")
qplot(x, y, data = df, geom = "tile") + 
  theme_nothing()

qplot(1:10, 1:10) + 
  annotation_custom(grob = ggplotGrob(qplot(1:10,1:10)), 8, Inf, -Inf, 2)

qplot(1:10, 1:10) + 
  annotation_custom(grob = ggplotGrob(qplot(1:10,1:10) + 
    theme_nothing()), 8, Inf, -Inf, 2)

qplot(1:10, 1:10) + 
  annotation_custom(grob = ggplotGrob(qplot(1:10,1:10) + 
    theme_inset()), 8, Inf, -Inf, 2)


# theme_nothing:  Make a blank ggplot2 theme.

library(ggplot2)

n <- 50
df <- expand.grid(x = 1:n,y = 1:n)[sample(n^2, 0.5*n^2), ]
p <- qplot(x, y, data = df, geom = "tile")
p
p + theme_nothing()
p + theme_nothing(legend = TRUE) # no difference
p +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0)) +
  theme_nothing()

qplot(1:10,1:10) +
  theme_nothing() +
  theme(panel.background = element_rect(fill = "black"))

df$class <- factor(sample(0:1, 0.5*n^2, replace = TRUE))
p <- qplot(x, y, data = df, geom = "tile", fill = class)
p
p + theme_nothing()
p + theme_nothing(legend = TRUE)
p <- p +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0))
p
p + theme_nothing()
p + theme_nothing(legend = TRUE)


# XY2LonLat:  Convert a tile coordinate to a lon/lat coordinate

XY2LonLat(480, 845, zoom = 11)
