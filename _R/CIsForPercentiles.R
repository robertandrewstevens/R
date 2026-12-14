# https://onlinecourses.science.psu.edu/stat414/node/317
# Home » Lesson 47: Distribution-Free Confidence Intervals for Percentiles
# For Any Percentile

# Example (continued)

# A sample of 26 offshore oil workers took part in a simulated escape exercise, 
# resulting in the following data on time (in seconds) to complete the escape:
#  
# 325   325   334   339   356   356   359   359   363
# 364   364   366   369   370   373   373   374   375
# 389   392   393   394   397   402   403   424
#
# Find a confidence interval for the 75th percentile, and calculate its confidence coefficient. 
# (The data are from the journal article "Oxygen Consumption and Ventilation During Escape from 
# an Offshore Platform," Ergonomics 1997: 281-292.)

y <- c(325, 325, 334, 339, 356, 356, 359, 359, 363,
       364, 364, 366, 369, 370, 373, 373, 374, 375,
       389, 392, 393, 394, 397, 402, 403, 424)
y
table(y)

q <- 0.75
N <- length(y)
(Rq <- q*(N + 1)) # Rank of q

(Rq1 <- floor(Rq)) # Rank of previous q integer
(Rq2 <- ceiling(Rq)) # Rank of next q integer
(rem <- Rq - Rq1) # remainder
y <- sort(y)
(Pq1 <- y[Rq1])
(Pq2 <- y[Rq2])

(Pq <- (1- rem)*Pq1 + rem*(Pq2))

(mu <- N*q)
(sigma2 <- N*q*(1 - q))
(sigma <- sqrt(sigma2))

y[16]
y[24]

qnorm(0.025)
qnorm(0.975)

(lcb <- mu + qnorm(0.025)*sigma)
(ucb <- mu + qnorm(0.975)*sigma)

y[ceiling(lcb)]
y[ceiling(ucb)]

(lcb <- mu + qnorm(0.05)*sigma)
(ucb <- mu + qnorm(0.95)*sigma)

y[ceiling(lcb)]
y[ceiling(ucb)]

(lcb <- mu + qnorm(0.1)*sigma)
(ucb <- mu + qnorm(0.9)*sigma)

y[ceiling(lcb)]
y[ceiling(ucb)]

(lcb <- mu + qnorm(0.01)*sigma)
(ucb <- mu + qnorm(0.99)*sigma)

y[ceiling(lcb)]
y[ceiling(ucb)]

# https://stat.ethz.ch/pipermail/r-help/2007-February/124958.html

q.CI <- function(x, p, P){
  # x is the sample, p (0<p<1) the quantile, P the confidence level
  # x[r] is the lower limit, x[s] the upper limit, of the CI
  x <- sort(x)
  n <- length(x)
  s <- min(which(pbinom((0:n), n, p) >= 1 - (1 - P)/2))
  r <- max(which(pbinom((0:n), n, p) <= (1 - P)/2))
  c(x[r], x[s])
}

q.CI(y, 0.75, 0.95)
