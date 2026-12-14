library(devtools)
devtools::install_github("dkahle/ggmap")

library(ggmap)
register_google(key = "AIzaSyBVVLVIW0bpQf6C7oZzwGLVYk-F4YKdw1g") 
curmap <- get_googlemap(center = c(lon = -95.3632715, lat = 29.7632836), source="google", maptype="satellite", crop=FALSE, zoom=10) 
ggmap(curmap)
