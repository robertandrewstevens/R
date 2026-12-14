#install.packages("data.table")

library(data.table)
library(h2o)
#library(devtools)

Sys.setenv(http_proxy = "http://a902185:ba3i46sr@proxy.dx.deere.com:80")
Sys.setenv(https_proxy = "https://a902185:ba3i46sr@proxy.dx.deere.com:80")

h2o.init(ip = '10.212.226.236', startH2O = FALSE)
h2o.clusterInfo()
############################################################################################################################

#load data using fread
wheat_207 <- fread("C:\\Users\\sc65149\\Documents\\ESRI\\GeoTIFF Processing\\NB\\output\\GMIL16_WHEAT207_YIELD_revised.csv", stringsAsFactors = T)
dim(wheat_207)
str(wheat_207)

wheat_207.h2o <- as.h2o(wheat_207)
colnames(wheat_207.h2o)

#dependent variable (Massflow)
y.dep <- 22

#independent variables (dropping ID variables)
x.indep <- c(3:21,23:61)

### Regression model
regression.model <- h2o.glm( y = y.dep, x = x.indep, training_frame = wheat_207.h2o, family = "gaussian")

h2o.performance(regression.model)

##Prediction
predict.reg <- as.data.frame(h2o.predict(regression.model, wheat_207.h2o))
plot(predict.reg)

###Deep Learning
system.time(dlearning.model <- h2o.deeplearning(y = y.dep,
                                                x = x.indep,
                                                training_frame = wheat_207.h2o,
                                                epoch = 60,
                                                hidden = c(100,100),
                                                activation = "Rectifier",
                                                seed = 1122
))
plot(dlearning.model)
############################################################################################################################

wheat_207_path = "C:\\Users\\sc65149\\Documents\\ESRI\\GeoTIFF Processing\\NB\\output\\GMIL16_WHEAT207_YIELD_revised.csv"
wheat_207.hex = h2o.uploadFile(path = wheat_207_path)
summary(wheat_207.hex,exact_quantiles=TRUE)
############################################################################################################################