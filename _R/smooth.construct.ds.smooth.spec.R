# https://stat.ethz.ch/R-manual/R-devel/library/mgcv/html/smooth.construct.ds.smooth.spec.html

#Examples

require(mgcv)
eg <- gamSim(2, n = 200,scale = 0.05)
str(eg)
#attach(eg)
op <- par(mfrow = c(2, 2), mar = c(4, 4, 1, 1))
b0 <- gam(y ~ s(x, z, bs = "ds", m = c(2, 0.0), k = 50), data = eg$data) ## tps
b  <- gam(y ~ s(x, z, bs = "ds", m = c(1, 0.5), k = 50), data = eg$data) ## first deriv penalty
b1 <- gam(y ~ s(x, z, bs = "ds", m = c(2, 0.5), k = 50), data = eg$data) ## modified 2nd deriv

with(eg$truth, persp(x, z, f, theta = 30)) ## truth
vis.gam(b0, theta = 30)
vis.gam(b , theta = 30)
vis.gam(b1, theta = 30)
