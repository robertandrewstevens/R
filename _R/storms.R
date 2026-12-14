# https://cran.r-project.org/web/packages/trajectories/trajectories.pdf

library(trajectories)

data(storms)
dim(storms)
plot(storms)
x <- approxTracksCollection(storms, by = "30 min", FUN = spline)
plot(x, col = 'red', add = TRUE)
