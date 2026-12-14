# To install specific version of SpatialEco (S. Challa, 02/09/18)

library(devtools)
proxy <- "http://proxyapp.dx.deere.com:80/" # John Deere's proxy server
cat("Using Proxy server:", proxy, "\n")
Sys.setenv("http_proxy" = proxy)
install_version("spatialEco", version = "0.1-5", repos = "http://cran.us.r-project.org")
install_version("spatialEco", version = "0.1-5", repos = "https://cran.rstudio.com")
