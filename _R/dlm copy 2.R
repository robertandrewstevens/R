# Package "dlm"
# August 29, 2013
# Title Bayesian and Likelihood Analysis of Dynamic Linear Models
# Version 1.1-3
# Date 2013-03-26


# arms Function to perform Adaptive Rejection Metropolis Sampling
# Examples

#### ==> Warning: running the examples may take a few minutes! <== ####
## Not run:
set.seed(4521222)

### Univariate densities

## Unif(-r, r)
y <- arms(runif(1, -1, 1),
		  function(x, r) 1, 
		  function(x, r) (x >- r)*(x < r), 
		  5000, 
		  r = 2)
summary(y)
hist(y, prob = TRUE, main = "Unif(-r, r); r = 2")

## Normal(mean, 1)
norldens <- function(x, mean) - (x - mean)^2/2
y <- arms(runif(1, 3, 17), 
          norldens, 
		  function(x, mean) ((x - mean) > -7)*((x - mean) < 7),
          5000, mean=10)
summary(y)
hist(y, prob = TRUE, main = "Gaussian(m, 1); m = 10")
curve(dnorm(x, mean = 10), 3, 17, add = TRUE)

## Exponential(1)
y <- arms(5, function(x) -x, function(x) (x > 0)*(x < 70), 5000)
summary(y)
hist(y, prob = TRUE, main = "Exponential(1)")
curve(exp(-x), 0, 8, add = TRUE)

## Gamma(4.5,1)
y <- arms(runif(1, 1e-4, 20), 
          function(x) 3.5*log(x) - x,
          function(x) (x > 1e-4)*(x < 20),
		  5000)
summary(y)
hist(y, prob = TRUE, main = "Gamma(4.5, 1)")
curve(dgamma(x, shape = 4.5, scale = 1), 1e-4, 20, add = TRUE)

## Gamma(0.5,1) (this one is not log-concave)
y <- arms(runif(1, 1e-8, 10),
          function(x) -0.5*log(x) - x,
          function(x) (x > 1e-8)*(x < 10),
		  5000)
summary(y)
hist(y, prob = TRUE, main = "Gamma(0.5, 1)")
curve(dgamma(x, shape = 0.5, scale = 1), 1e-8, 10, add = TRUE)

## Beta(.2,.2) (this one neither)
y <- arms(runif(1),
          function(x) (0.2 - 1)*log(x) + (0.2 - 1)*log(1 - x),
          function(x) (x > 1e-5)*(x < 1-1e-5),
		  5000)
summary(y)
hist(y, prob = TRUE, main = "Beta(0.2, 0.2)")
curve(dbeta(x, 0.2, 0.2), 1e-5, 1 - 1e-5, add = TRUE)

## Triangular
y <- arms(runif(1, -1, 1),
          function(x) log(1 - abs(x)),
		  function(x) abs(x) < 1,
		  5000)
summary(y)
hist(y, prob = TRUE, ylim=c(0, 1), main = "Triangular")
curve(1 - abs(x), -1, 1, add = TRUE)

## Multimodal examples (Mixture of normals)
lmixnorm <- function(x, weights, means, sds) {
  log(crossprod(weights, exp(-0.5*((x - means)/sds)^2 - log(sds))))
}
y <- arms(0, lmixnorm, 
          function(x,...) (x > (-100))*(x < 100),
		  5000,
		  weights = c(1, 3, 2),
          means=c(-10, 0, 10), 
		  sds=c(1.5, 3, 1.5))
summary(y)
hist(y, prob = TRUE, main = "Mixture of Normals")
curve(colSums(c(1, 3, 2)/6*dnorm(matrix(x, 3, length(x), byrow = TRUE),
      c(-10, 0, 10), c(1.5, 3, 1.5))),
      par("usr")[1], par("usr")[2], add = TRUE)

### Bivariate densities

## Bivariate standard normal
y <- arms(c(0,2), 
          function(x) -crossprod(x)/2,
          function(x) (min(x) > -5)*(max(x) < 5),
		  500)
plot(y, main = "Bivariate standard normal", asp = 1)

## Uniform in the unit square
y <- arms(c(0.2,.6),
          function(x) 1,
          function(x) (min(x) > 0)*(max(x) < 1),
		  500)
plot(y, main = "Uniform in the unit square", asp = 1)
polygon(c(0, 1, 1, 0), c(0, 0, 1, 1))

## Uniform in the circle of radius r
y <- arms(c(0.2,0), 
          function(x,...) 1,
          function(x,r2) sum(x^2) < r2, 
		  500, 
		  r2 = 2^2)
plot(y, main = "Uniform in the circle of radius r; r = 2", asp = 1)
curve(-sqrt(4 - x^2), -2, 2, add = TRUE)
curve( sqrt(4 - x^2), -2, 2, add = TRUE)

## Uniform on the simplex
simp <- function(x) if (any(x < 0) || (sum(x) > 1)) 0 else 1
y <- arms(c(0.2, 0.2), function(x) 1, simp, 500)
plot(y, xlim = c(0, 1), ylim = c(0, 1), main = "Uniform in the simplex", asp = 1)
polygon(c(0, 1, 0), c(0, 0, 1))

## A bimodal distribution (mixture of normals)
bimodal <- function(x) {
 log(prod(dnorm(x, mean = 3)) + prod(dnorm(x, mean = -3)))
}
y <- arms(c(-2, 2), bimodal, function(x) all(x > (-10))*all(x < (10)), 500)
plot(y, main = "Mixture of bivariate Normals", asp = 1)

## A bivariate distribution with non-convex support
support <- function(x) {
  return(as.numeric(   -1 < x[2] &&
                     x[2] <    1 &&
					   -2 < x[1] &&
                    (x[1] <    1 || crossprod(x - c(1, 0)) < 1)))
}

Min.log <- log(.Machine$double.xmin) + 10
logf <- function(x) {
  if (x[1] < 0) return(log(1/4))
  else
    if (crossprod(x - c(1, 0)) < 1 ) return(log(1/pi))
  return(Min.log)
}

x <- as.matrix(expand.grid(seq(-2.2, 2.2, length = 40), 
                           seq(-1.1, 1.1, length = 40)))
y <- sapply(1:nrow(x), function(i) support(x[i, ]))
plot(x, type="n", asp = 1)
points(x[y == 1, ], pch = 1, cex = 1, col = "green")
z <- arms(c(0, 0), logf, support, 1000)
points(z, pch = 20, cex = 0.5, col = "blue")
polygon(c(-2, 0, 0, -2), c(-1, -1, 1, 1))
curve(-sqrt(1 - (x - 1)^2), 0, 2, add = TRUE)
curve( sqrt(1 - (x - 1)^2), 0, 2, add = TRUE)
sum(z[ , 1] < 0) # sampled points in the square
sum(apply(t(z) - c(1, 0), 2, crossprod) < 1) # sampled points in the circle

## End(Not run)

# ARtransPars Function to parametrize a stationary AR process
# Examples

(ar <- ARtransPars(rnorm(5)))
all(Mod(polyroot(c(1, -ar))) > 1) # TRUE

# bdiag Build a block diagonal matrix
# Examples

bdiag(matrix(1:4, 2, 2), diag(3))
bdiag(matrix(1:6, 3, 2), matrix(11:16, 2, 3))

# convex.bounds Find the boundaries of a convex set
# Examples
## boundaries of a unit circle
convex.bounds(c(0, 0), c(1, 1), indFunc = function(x) crossprod(x) < 1)

# dlm dlm objects
# Examples

## Linear regression as a DLM
x <- matrix(rnorm(10), nc = 2)
mod <- dlmModReg(x)
is.dlm(mod)

## Adding dlm's
dlmModPoly() + dlmModSeas(4) # linear trend plus quarterly seasonal component


# dlmBSample Draw from the posterior distribution of the state vectors
# Examples

nileMod <- dlmModPoly(1, dV = 15099.8, dW = 1468.4)
nileFilt <- dlmFilter(Nile, nileMod)
nileSmooth <- dlmSmooth(nileFilt) # estimated "true" level
plot(cbind(Nile, nileSmooth$s[-1]), plot.type = "s",
     col = c("black", "red"), ylab = "Level",
     main = "Nile river", lwd = c(2, 2))
for (i in 1:10) # 10 simulated "true" levels
  lines(dlmBSample(nileFilt[-1]), lty = 2)

# dlmFilter DLM filtering
# Examples

nileBuild <- function(par) {
  dlmModPoly(1, dV = exp(par[1]), dW = exp(par[2]))
}
nileMLE <- dlmMLE(Nile, rep(0,2), nileBuild)
nileMLE$conv
nileMod <- nileBuild(nileMLE$par)
V(nileMod)
W(nileMod)
nileFilt <- dlmFilter(Nile, nileMod)
nileSmooth <- dlmSmooth(nileFilt)
plot(cbind(Nile, nileFilt$m[-1], nileSmooth$s[-1]), plot.type = "s",
     col=c("black", "red", "blue"), ylab = "Level", main = "Nile river",
	 lwd = c(1,2,2))

	 
# dlmForecast Prediction and simulation of future observations
# Examples
## Comparing theoretical prediction intervals with sample quantiles
set.seed(353)
n <- 20
m <- 1
p <- 5
mod <- dlmModPoly() + dlmModSeas(4, dV = 0)
W(mod) <- rwishart(2*p, p) * 1e-1
m0(mod) <- rnorm(p, sd = 5)
C0(mod) <- diag(p) * 1e-1
new <- 100
fore <- dlmForecast(mod, nAhead = n, sampleNew = new)
ciTheory <- (outer(sapply(fore$Q, FUN = function(x) sqrt(diag(x))), 
             qnorm(c(0.1,0.9))) + as.vector(t(fore$f)))
ciSample <- t(apply(array(unlist(fore$newObs), dim = c(n, m, new))[ , 1, ], 1,
                    FUN = function(x) quantile(x, c(0.1, 0.9))))
plot.ts(cbind(ciTheory, fore$f[ , 1]), plot.type = "s",
        col = c("red","red","green"), ylab = "y")
for (j in 1:2) lines(ciSample[ , j], col = "blue")
legend(2,-40,
       legend = c("forecast mean", "theoretical bounds", "Monte Carlo bounds"),
       col = c("green","red","blue"), lty = 1, bty = "n")

	   
# dlmGibbsDIG Gibbs sampling for d-inverse-gamma model
# Examples
## See the package vignette for an example


# dlmLL Log likelihood evaluation for a state space model
# Examples
##---- See the examples for dlmMLE ----


# dlmMLE Parameter estimation by maximum likelihood
# Examples
data(NelPlo)

### multivariate local level -- seemingly unrelated time series
buildSu <- function(x) {
  Vsd <- exp(x[1:2])
  Vcorr <- tanh(x[3])
  V <- Vsd %o% Vsd
  V[1,2] <- V[2, 1] <- V[1, 2] * Vcorr
  Wsd <- exp(x[4:5])
  Wcorr <- tanh(x[6])
  W <- Wsd %o% Wsd
  W[1, 2] <- W[2, 1] <- W[1, 2] * Wcorr
  return(list(
    m0 = rep(0, 2),
    C0 = 1e7 * diag(2),
    FF = diag(2),
    GG = diag(2),
    V = V,
    W = W))
}

suMLE <- dlmMLE(NelPlo, rep(0, 6), buildSu); suMLE
buildSu(suMLE$par)[c("V", "W")]
StructTS(NelPlo[, 1], type = "level") ## compare with W[1, 1] and V[1, 1]
StructTS(NelPlo[, 2], type = "level") ## compare with W[2, 2] and V[2, 2]

## multivariate local level model with homogeneity restriction
buildHo <- function(x) {
  Vsd <- exp(x[1:2])
  Vcorr <- tanh(x[3])
  V <- Vsd %o% Vsd
  V[1, 2] <- V[2, 1] <- V[1, 2] * Vcorr
  return(list(
    m0 = rep(0, 2),
    C0 = 1e7 * diag(2),
    FF = diag(2),
    GG = diag(2),
    V = V,
    W = x[4]^2 * V))
}

hoMLE <- dlmMLE(NelPlo, rep(0,4), buildHo)
hoMLE
buildHo(hoMLE$par)[c("V","W")]


# dlmModARMA Create a DLM representation of an ARMA process
# Examples

## ARMA(2,3)
dlmModARMA(ar = c(0.5, 0.1), ma = c(0.4, 2, 0.3), sigma2 = 1)

## Bivariate ARMA(2,1)
dlmModARMA(ar = list(matrix(1:4, 2, 2), matrix(101:104, 2, 2)),
           ma = list(matrix(-4:-1, 2, 2)), sigma2 = diag(2))

# dlmModPoly Create an n-th order polynomial DLM
# Examples

## the default
dlmModPoly()

## random walk plus noise
dlmModPoly(1, dV = .3, dW = .01)


# dlmModReg Create a DLM representation of a regression model
# Examples

x <- matrix(runif(6,4,10), nc = 2)
x
dlmModReg(x)
dlmModReg(x, addInt = FALSE)


# dlmModSeas Create a DLM for seasonal factors
# Examples

## seasonal component for quarterly data
dlmModSeas(4, dV = 3.2)

# dlmModTrig Create Fourier representation of a periodic DLM component
# Examples

dlmModTrig(s = 3)
dlmModTrig(tau = 3, q = 1) # same thing
dlmModTrig(s = 4) # for quarterly data
dlmModTrig(s = 4, q = 1)
dlmModTrig(tau = 4, q = 2) # a bad idea!
m1 <- dlmModTrig(tau = 6.3, q = 2)
m1
m2 <- dlmModTrig(om = 2 * pi / 6.3, q = 2)
all.equal(unlist(m1), unlist(m2))


# dlmRandom Random DLM
# Examples

dlmRandom(1, 3, 5)


# dlmSmooth DLM smoothing
# Examples

s <- dlmSmooth(Nile, dlmModPoly(1, dV = 15100, dW = 1470))
plot(Nile, type = "o")
lines(dropFirst(s$s), col = "red")

## Multivariate
set.seed(2)
tmp <- dlmRandom(3, 5, 20)
obs <- tmp$y
m <- tmp$mod
rm(tmp)

f <- dlmFilter(obs, m)
s <- dlmSmooth(f)
all.equal(s, dlmSmooth(obs, m))

# dlmSum Outer sum of Dynamic Linear Models
# Examples
m1 <- dlmModPoly(2)
m2 <- dlmModPoly(1)
dlmSum(m1, m2)
m1 %+% m2 # same thing


# dlmSvd2var Compute a nonnegative definite matrix from its Singular Value Decomposition
# Examples

x <- matrix(rnorm(16),4,4)
x <- crossprod(x)
tmp <- La.svd(x)
all.equal(dlmSvd2var(tmp$u, sqrt(tmp$d)), x)

## Vectorized usage
x <- dlmFilter(Nile, dlmModPoly(1, dV=15099, dW=1469))
x$se <- sqrt(unlist(dlmSvd2var(x$U.C, x$D.C)))

## Level with 50% probability interval
plot(Nile, lty = 2)
lines(dropFirst(x$m), col = "blue")
lines(dropFirst(x$m - 0.67*x$se), lty = 3, col = "blue")
lines(dropFirst(x$m + 0.67*x$se), lty = 3, col = "blue")


# dropFirst Drop the first element of a vector or matrix
# Examples

(pres <- dropFirst(presidents))
start(presidents)
start(pres)


# FF Components of a dlm object
# Examples
set.seed(222)
mod <- dlmRandom(5, 6)
all.equal(FF(mod), mod$FF)
all.equal(V(mod), mod$V)
all.equal(GG(mod), mod$GG)
all.equal(W(mod), mod$W)
all.equal(m0(mod), mod$m0)
all.equal(C0(mod), mod$C0)
m0(mod)
m0(mod) <- rnorm(6)
C0(mod)
C0(mod) <- rwishart(10, 6)

### A time-varying model
mod <- dlmModReg(matrix(rnorm(10), 5, 2))
JFF(mod)
X(mod)


# mcmc Utility functions for MCMC output analysis
# Examples

x <- matrix(rexp(1000), nc = 4)
dimnames(x) <- list(NULL, LETTERS[1:NCOL(x)])
mcmcSD(x)
mcmcMean(x)
em <- ergMean(x, m = 51)
plot(ts(em, start = 51), xlab = "Iteration", main = "Ergodic means")


# NelPlo Nelson-Plosser macroeconomic time series
# Examples

data(NelPlo)
plot(NelPlo)


# residuals.dlmFiltered One-step forecast errors
# Examples

## diagnostic plots
nileMod <- dlmModPoly(1, dV = 15100, dW = 1468)
nileFilt <- dlmFilter(Nile, nileMod)
res <- residuals(nileFilt, sd = FALSE)
qqnorm(res)
tsdiag(nileFilt)


# rwishart Random Wishart matrix
# Examples

rwishart(25, p = 3)
a <- matrix(rnorm(9), 3)
rwishart(30, SqrtSigma = a)
b <- crossprod(a)
rwishart(30, Sigma = b)


# USecon US macroeconomic time series
# Examples

data(USecon)
plot(USecon)
