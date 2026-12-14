# https://stackoverflow.com/questions/28597149/add-xy-points-to-raster-map-generated-by-levelplot

library(sp)
library(latticeExtra)

s <- stack(replicate(2, raster(matrix(runif(100), 10))))
xy <- data.frame(coordinates(sampleRandom(s, 10, sp=TRUE)),
                 z1=runif(10), z2=runif(10))

levelplot(s, margin=FALSE, at=seq(0, 1, 0.05)) + 
  layer(sp.points(xy, pch=ifelse(pts$z1 < 0.5, 2, 3), cex=2, col=1), columns=1) +
  layer(sp.points(xy, pch=ifelse(pts$z2 < 0.5, 2, 3), cex=2, col=1), columns=2)

head(s)
head(xy)

# https://gis.stackexchange.com/questions/175108/add-a-point-on-a-spplot-in-r

library("sp")
library("latticeExtra")

data(meuse)
data(meuse.grid)

coordinates(meuse.grid) <- ~x+y
proj4string(meuse.grid) <- CRS("+init=epsg:28992")

p <- spplot(meuse.grid, "dist")
print(p)

p + layer(panel.points(x, y, col="green", pch=19), data=meuse)

# https://stackoverflow.com/questions/41949694/how-to-overlay-the-cernatin-point-value-in-levelplot-using-r

p = c(-3.9837500 -2.6327150 -1.4857878 -1.0200000 -0.7716000)
lat = c(28.80046, 28.80381, 28.81314, 28.81314, 28.81144)
lon = c(83.49621, 83.49524, 83.49450, 83.49450, 83.49201)

df <- data.frame(lat = lat, lon= lon, z = p)
coordinates(df) <- ~lon+lat
crs(df) <- projection(yourRas)

#And add to rasterVis plot with 'sp.points'
levelplot(yourRas) +
  layer(sp.points(df, size=3))
