# http://rastervis.r-forge.r-project.org/ (now http://oscarperpinan.github.io/rastervis/)

# rasterVis

#The raster package defines classes and methods for spatial raster data access and manipulation. The rasterVis package complements raster providing a set of methods for enhanced visualization and interaction. The stable release of rasterVis can be found at CRAN. The development version is at R-Forge. 

# This page has been generated with org-mode. You can download the org file and the R code. 

# Let's show some of its functionalities with some examples, using data from the CMSAF project as described here (download data). 
# Box location for "SISmm2008_CMSAF.zip"
# https://app.box.com/shared/rl51y1t9sldxk54ogd44


library(raster)
library(rasterVis)
library(ncdf)

old <- getwd()
##change to your folder...
setwd('CMSAF')
listFich <- dir(pattern='2008')
stackSIS <- stack(listFich)
stackSIS <- stackSIS*24 # from irradiance (W/m2) to irradiation Wh/m2
setwd(old)

idx <- seq(as.Date('2008-01-15'), as.Date('2008-12-15'), 'month')

SISmm <- setZ(stackSIS, idx)
#layerNames(SISmm) <- month.abb # now obsolete

# https://codecov.io/github/Bioconductor-mirror/GGtools/R/basicappraise.R?ref=d0e7806071c43e1c18dc9e73f884778828ecd5f1
#.standardNames = c("seqnames", "start", "end", "width", "strand", "snp", 
#                   "snplocs", 
#                   "score", "ests", "se", "fdr", "probeid", "MAF", "dist.mid", "mindist", 
#                   "genestart", "geneend", "isgwashit", "chromcat878", "permScore_1", 
#                   "permScore_2", "permScore_3", "PHRED")

# https://github.com/cran/raster/blob/master/R/rasterOptions.R
.standardnames <- function(..., standardnames) {
  if (missing(standardnames)) { 
    standardnames <- getOption('rasterStandardNames')
    if (is.null(standardnames)) {
      return(TRUE)  # the default
    } else {
      try (todisk <- as.logical(standardnames))
      if (is.logical(standardnames)) {
        return(standardnames)
      } else {
        return(TRUE)
      }
    }
  } else { 
    if (is.logical(todisk)) {
      return(todisk)
    } else {
      return(TRUE)
    }
  }
}


# https://r-forge.r-project.org/scm/viewvc.php/pkg/raster/R/layerNames.R?view=markup&root=raster&pathrev=2255
# Author: Robert J. Hijmans, r.hijmans@gmail.com
# Date:  October 2008
# Version 0.9
# Licence GPL v3

.uniqueNames <- function(x, sep='.') {
  y <- as.matrix(table(x))
  y <- y[y[,1] > 1, ,drop=F]
  if (nrow(y) > 0) {
    y <- rownames(y)
    for (i in 1:length(y)) {
      j <- which(x==y[i])
      x[j] <- paste(x[j], sep, 1:length(j), sep='')
    }
  }
  x
}

.goodNames <- function(ln, prefix='layer') {
  ln <- trim(as.character(ln))
  ln[is.na(ln)] <- ""
  if (.standardnames()) {
    ln[ln==''] <- prefix
    ln <- make.names(ln, unique=FALSE)
  }
  .uniqueNames(ln)
}

setMethod('names', signature(x='Raster'), 
          function(x) { 
            ln <- x@layernames
            ln <- ln[1:nlayers(x)]
            .goodNames(as.vector(ln))
          }
)

layerNames <- function(x) {
  ln <- x@layernames
  ln <- ln[1:nlayers(x)]
  .goodNames(as.vector(ln))
}

setMethod('names<-', signature(x='Raster'), 
          function(x, value)  {
            'layerNames<-'(x, value)
          }
)

'layerNames<-' <- function(x, value) {
  nl <- nlayers(x)
  if (is.null(value)) {
    value <- rep('', nl)
  } else if (length(value) != nl) {
    stop('incorrect number of layer names')
  }
  x@layernames <- .goodNames(value)
  if (inherits(x, 'RasterStack')){
    for (i in 1:nl) {
      x@layers[[i]]@layernames <- x@layernames[i]
    }
  }
  return(x)
}

layerNames(SISmm) <- month.abb

#Error in checkAtAssignment("RasterBrick", "layernames", "character") : 
#  'layernames' is not a slot in class "RasterBrick" 
# instead:  try new version


# Level plots

# The first step is to display the content with a levelplot: 

levelplot(SISmm)

If only one layer is chosen, this method displays a marginal plot of a function across each coordinate: 
levelplot(SISmm, layers=1, FUN.margin=median, contour=TRUE)

The result of this call is a trellis object. The latticeExtra package provides the layer function to add contents. For example, let's add the administrative borders. This information is available here: 
  library(maptools)
proj <- CRS('+proj=latlon +ellps=WGS84')
##Change to your folder
mapaSHP <- readShapeLines('ESP_adm/ESP_adm2.shp', proj4string=proj)

p <- levelplot(SISmm, layers=1, FUN.margin=median)
p + layer(sp.lines(mapaSHP, lwd=0.8, col='darkgray'))

Log scale
The zscaleLog argument controls whether the object will be log transformed before being passed to the panel function. Defaults to 'NULL', in which case the Raster* is not transformed. Other possible values are any number that works as a base for taking logarithm, 'TRUE' (which is equivalent to 10), and '"e"' (for the natural logarithm). As a side effect, the colorkey is labeled differently. 
f <- system.file("external/test.grd", package="raster")
r <- raster(f)
levelplot(r^2, zscaleLog=TRUE, contour=TRUE)

Themes
The previous plots used the default theme of rasterVis, rasterTheme. This theme defines a sequential palette with yellow, orange and red. There are three more themes in rasterVis: GrTheme (with a grey palette), BTCTheme (defined with the BTC palette of the hexbin package) and RdBuTheme (with a diverging palette with red and blue). 
The irradiation of August is: 
  Aug <- raster(SISmm, 8)
and its overall mean is calculated with cellStats: 
  meanAug <- cellStats(Aug, mean)
The diverging palette is specially well suited to this data: 
  levelplot(Aug-meanAug, par.settings=RdBuTheme)

Besides, it is easy to define a new theme with a different palette. For example, using a sequential palette from colorspace: 
  library(colorspace)
myTheme=rasterTheme(region=sequential_hcl(10, power=2.2))
levelplot(Aug, par.settings=myTheme, contour=TRUE)

or with the colour-blindness corrections from the dichromat package: 
  library(dichromat)
myTheme <- rasterTheme(region=dichromat(terrain.colors(15)))
levelplot(Aug, par.settings=myTheme)

Scatterplots and histograms
There are methods to show scatter plots and hexbin plots of the layers and coordinates of a Raster object: 
  ##Relation between the January & February versus July radiation for four
  ##differents longitude regions.
  xyplot(Jan+Feb~Jul|cut(x, 4), data=SISmm, auto.key=list(space='right'))
##Faster with hexbinplot
hexbinplot(Jan~Jul|cut(x, 6), data=SISmm)



.a method for scatter plot matrices: 
  splom(SISmm)

..and methods for histograms, box-and-whisker and violin plots or density estimates: 
  histogram(SISmm)
densityplot(SISmm)
bwplot(SISmm)





These methods accept a FUN argument to be applied to the z slot of the Raster object. The result of this function is used as the grouping variable of the plot: 
  histogram(SISmm, FUN=as.yearqtr)
Space-time plots
The z slot of this Raster object stores a time index. This 3D space-time Raster object can be displayed with a hovmoller diagram. 
The hovmoller method uses the function xyLayer, which creates a RasterLayer from a function of the coordinates. 
f <- system.file("external/test.grd", package="raster")
r <- raster(f)
dirXY <-xyLayer(r, sqrt(x^2 + y^2))
dirXY
For example, the next code builds a hovmoller diagram showing the time evolution of the mean value along the latitude: 
  library(zoo)

url <- "ftp://ftp.wiley.com/public/sci_tech_med/spatio_temporal_data/"
sst.dat = read.table(paste(url, "SST011970_032003.dat", sep=''), header = FALSE) 
sst.ll = read.table(paste(url, "SSTlonlat.dat", sep=''), header = FALSE)

spSST <- SpatialPointsDataFrame(sst.ll, sst.dat)
gridded(spSST) <- TRUE
proj4string(spSST) = "+proj=longlat +datum=WGS84"
SST <- brick(spSST)

idx <- seq(as.Date('1970-01-01'), as.Date('2003-03-01'), by='month')
idx <- as.yearmon(idx)
SST <- setZ(SST, idx)
layerNames(SST) <- as.character(idx)
hovmoller(SST, contour=FALSE, panel=panel.levelplot.raster,
          interpolate=TRUE, par.settings=RdBuTheme)

The horizonplot and xyplot methods also are useful for the space-time Raster objects: 
  horizonplot(SST)

Vector field plots
The function slopeAspect from raster provides the vector field (gradient) from a scalar field stored in a RasterLayer object. The magnitude (slope) and direction (aspect) of the vector field is usually displayed with a set of arrows (e.g. quiver in Matlab). 
rasterVis includes a method, vectorplot, to calculate and display this vector field. This method is not restricted to the RasterLayer class. 
df <- expand.grid(x=seq(-2, 2, .1), y=seq(-2, 2, .1))
df$z <- with(df, (3*x^2 + y)*exp(-x^2-y^2))

r <- rasterFromXYZ(df)
projection(r) <- CRS("+proj=longlat +datum=WGS84")

vectorplot(r, par.settings=RdBuTheme)

If the Raster* object passed to vectorplot is a vector field (isField=TRUE), the slopeAspect calculation is skipped. 
Interaction
This package includes two functions to interact with the trellis objects. 
The identifyRaster method labels and returns points of a trellis graphic according to mouse clicks. It is commonly used after levelplot, although it can be also used after xyplot, hexbinplot or even splom: 
  levelplot(SISmm)

##Do not close the last graphical window.  Use the left button of the
##mouse to identify points and the right button to finish

chosen <- identifyRaster(SISmm, layer=3, values=TRUE)
chosen
The chooseRegion function provides a set of points (in the form of a SpatialPoints object) inside a region defined by several mouse clicks: 
  ##Use the left button of the mouse to build a border with points, and
  ##the right button to finish.  The points enclosed by the border will
  ##be highlighted and returned as a SpatialPoints object.
  reg <- chooseRegion()
summary(reg)
Date: [2011-11-28]
Author: Oscar Perpinan Lamigueiro
Org version 7.7 with Emacs version 23
Validate XHTML 1.0 


  