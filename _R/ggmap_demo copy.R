#*****************************************************************
# ggmap_demo                                                     *
# Packages and Functions                                         *
#*****************************************************************
# ToDo                                                        ----                                                  
#*****************************************************************
# Create examples for every function
# Add package descriptions
#*****************************************************************
# 0. Packages                                                 ----                                                  
#*****************************************************************
library(sf)
library(raster)
library(spData)
library(rgeos)
library(ggmap)
#*****************************************************************
# 1. Functions                                                ----                                                  
#*****************************************************************
# Function to check if polygon is inside a given extent
poly_within_extent <- function(sf_extent,sf_polygon,debug_msg=NA) {
  is_contained <- gContains(as(sf_extent,"Spatial"),as(sf_polygon,"Spatial"))
  # Debug Function
  if(debug_msg==TRUE) {
    mapview(sf_extent,color="cyan") + mapview(sf_polygon,color="red",lwd=3)
  } else{
    return(is_contained)
  }
}

# Function to modify the bbox of an object
change_bbox <- function(current_bbox,left=0.1,top=0.1,bottom=0.1,right=0.1) {
  bbox_new <- current_bbox
  # > extent(rasterlayer)
  # xmin       : 533359.8 [1] 
  # xmax       : 535039.8 [2]
  # ymin       : 5676241  [3]
  # ymax       : 5677751  [4]
  
  # ranges of x and y values
  xrange <- bbox_new[3] - bbox_new[1]     # x-range: xmax - xmin
  yrange <- bbox_new[4] - bbox_new[2]   # y-range: ymax - ymin
  
  # 10% more space on each side, 10% more at the bottom (for legend,...)
  bbox_new[1] <- bbox_new[1] - (left * xrange)  # left
  bbox_new[2] <- bbox_new[2] - (top * yrange)   # bottom
  bbox_new[3] <- bbox_new[3] + (bottom * xrange)   # right
  bbox_new[4] <- bbox_new[4] + (right * yrange)   # top
  return (bbox_new)
}

# Function to create a bbox sf_polygon, with options to modify its extends in %
bbox_create_bbox_polygon <- function(sf_or_raster_object,left=0.0,top=0.0,bottom=0.0,right=0.0) {
  bbox <- st_bbox(sf_or_raster_object)
  bbox <- change_bbox(bbox,left,top,bottom,right)
  # Create SF polygon of bbox
  bbox_sf <- st_sf(st_as_sfc(bbox))
  return(bbox_sf)
}

# Function to get a usable google sattelite map in ratser format
get_google_rastermap <- function(sf_object,api_key=F,zoomlevel=14,auto_zoom=F,left=0,top=0,bottom=0,right=0,as_raster=T,crop=T) {
  # References: http://rstudio-pubs-static.s3.amazonaws.com/16660_7d1ab1b355344578bbacb0747fd485c8.html
  # CRS of Output:  "+init=epsg:3857 +proj=merc +a=6378137 +b=6378137  +lat_ts=0.0 +lon_0=0.0 +x_0=0.0 +y_0=0 +k=1.0 +units=m +nadgrids=@null +no_defs" 
  # api_key:        Input an Google-API key if you dont have it in your environment
  # zoomlevel:      Zoom in or out of map, > = closer, < == farther
  # auto_zoom:      Find the best zoomlevel based on the extend of your sf_object, it starts with your zoomlevel
  # left,..,bottom: Factor to increase/decrease the extent of your sf_object to get larger sattelite map
  # as_raster:      True == rasterobject, False== gmap object without crop
  # crop:           Crop the sattelite map with the extend of your sf_object 
  # ***************************************************************************************************visua
  # CRS for Lat/Lon
  the_crs <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84"
  # Create Bounding Box of sf_object
  # Transform to wgs84
  bbox_wgs84 <- st_bbox(st_transform(sf_object,the_crs))
  bbox_wgs84 <- change_bbox(bbox_wgs84,left,top,bottom,right)
  # Create SF polygon of bbox
  bbox_wgs84_sf <- st_sf(st_as_sfc(bbox_wgs84))
  
  # Extract entent
  lat_bottom = bbox_wgs84[1]   # bottom latitude
  lat_top    = bbox_wgs84[3]   # top latitude
  lon_left   = bbox_wgs84[2]   # left longitude
  lon_right  = bbox_wgs84[4]   # right longitude
  
  # create middle point from bbox coordinates
  cen <- c(lat_bottom + (lat_top - lat_bottom)/2, lon_left + (lon_right - lon_left)/2)
  
  # Register API key if not already done
  if (api_key != F) {
    ggmap::register_google(api_key)
  }
  
  # Find the best zoomlevel for this map
  if (auto_zoom == T) {
    new_zoomlevel <- NA
    old_zoomlevel <- 0 
    while (is.na(new_zoomlevel)==TRUE) {
      print(paste0("Current Zoomlevel: ",zoomlevel))
      # create map of field with get_googlemap
      gmap <- ggmap::get_map(location = cen, maptype = "hybrid", source = "google",
                             crop = FALSE, zoom = zoomlevel)
      extent_gmap <- extent(unlist(attr(gmap, which = "bb"))[c(2,4,1,3)]) %>% st_bbox() %>% st_as_sfc()
      extent_bbox <- extent(bbox_wgs84_sf)%>% st_bbox() %>% st_as_sfc()
      
      plot(extent_bbox,border="red")
      plot(extent_gmap,border="blue",add=T)
      Sys.sleep(4)
      if (poly_within_extent(extent_gmap,extent_bbox,F)==TRUE) {
        old_zoomlevel <- zoomlevel
        zoomlevel     <- zoomlevel + 1
        print(paste0("Zoomlevel increased: ",zoomlevel))
      } else {
        zoomlevel     <- zoomlevel - 1
        print(paste0("Zoomlevel decreased: ",zoomlevel))
      }
      print(paste0("Old Zoom: ",old_zoomlevel," New Zoom: ",zoomlevel))
      if (old_zoomlevel == zoomlevel) {
        print(paste0("Best Zoom:",zoomlevel))
        new_zoomlevel <- zoomlevel
        break()
      }
    }
  }
  
  # create map of field with get_googlemap
  gmap <- get_map(location = cen, maptype = "hybrid", source = "google",
                  crop = FALSE, zoom = zoomlevel)
  plot(gmap)
  
  # Convert to a standard raster object
  # Cropping only works with standard raster object
  if (as_raster==TRUE) {
    # 1.1 Convert ggmap output to raster brick layer
    mgmap <- as.matrix(gmap)
    vgmap <- as.vector(mgmap)
    vgmaprgb <- col2rgb(vgmap)
    gmapr <- matrix(vgmaprgb[1,  ], ncol = ncol(mgmap), nrow = nrow(mgmap))
    gmapg <- matrix(vgmaprgb[2,  ], ncol = ncol(mgmap), nrow = nrow(mgmap))
    gmapb <- matrix(vgmaprgb[3,  ], ncol = ncol(mgmap), nrow = nrow(mgmap))
    rgmaprgb <- brick(raster(gmapr), raster(gmapg), raster(gmapb))
    rm(gmapr, gmapg, gmapb)
    
    # 1.2 Assume output of get_map()is in "Lon, Lat WGS84"
    projection(rgmaprgb) <- CRS("+proj=merc +a=6378137 +b=6378137 +lat_ts=0.0 +lon_0=0.0 +x_0=0.0 +y_0=0 +k=1.0 +units=m +nadgrids=@null +wktext  +no_defs")
    # Add correct geographic extend backl to object
    extent(rgmaprgb) <- unlist(attr(gmap, which = "bb"))[c(2,4,1,3)]
    # Testoutput
    rgmaprgb
    plotRGB(rgmaprgb)
    if (crop==T) {
      # Crop Raster Image with original extend
      cropped_map <- crop(rgmaprgb, extent(bbox_wgs84_sf))
      plotRGB(cropped_map)
      return(cropped_map)
    } else(
      return(rgmaprgb)
    )
  } else {
    return(gmap)
  }
}


#*****************************************************************
# 1. Demo                                                     ----                                                  
#*****************************************************************

germany = st_sf(world[world$name_long == "Germany", ])

# Test Visulaization 
sat_map <- get_google_rastermap(germany,"AIzaSyCW9-g-B-19jhg68gKGaQwNM9_gbB4_NWM",zoomlevel = 5,auto_zoom = T,left=0.0,top=0.0,bottom=0.0,right=0.0,crop=F,as_raster = F)
plot(sat_map)





