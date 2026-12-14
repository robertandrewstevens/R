# https://www.rdocumentation.org/packages/qcc/versions/2.6/topics/ewma

library(qcc)
library(ggplot2)

##
## Grouped-data
##
data(pistonrings)
#attach(pistonrings)
diameter <- with(pistonrings, qcc.groups(diameter, sample))

q <- ewma(diameter[1:25, ], lambda = 0.2, nsigmas = 3)
summary(q)

q <-  ewma(diameter[1:25, ], lambda = 0.2, nsigmas = 2.7, newdata = diameter[26:40, ], plot = FALSE) 
summary(q)
plot(q)

##
## Individual observations
##
x <- c(33.75, 33.05, 34, 33.81, 33.46, 34.02, 33.68, 33.27, 33.49, 33.20,
       33.62, 33.00, 33.54, 33.12, 33.84) # viscosity data (Montgomery, pag. 242)
q <-  ewma(x, lambda = 0.2, nsigmas = 2.7)
summary(q)

# https://people.orie.cornell.edu/davidr/SDAFE2/Rscripts/SDAFE2.R
# EWMA estimation functions 

nllik.ewma <- function(lambda, innov){
  clambda <- 1 - lambda
  Sigma.hat <- var(innov)
  invSigma.hat <- chol2inv(chol(Sigma.hat)) # invSigma.hat = solve(Sigma.hat)
  detSigma.hat <- det(Sigma.hat)
  llik <- -0.5*log(detSigma.hat) - 0.5*crossprod(innov[1,],invSigma.hat) %*% innov[1,]
  llik <- llik -0.5*log(detSigma.hat) - 0.5*crossprod(innov[2,], invSigma.hat) %*% innov[2,]
  n <- dim(innov)[1]
  for(i in 3:n){
    atm1 <- innov[(i - 1), ]
    at <- innov[i, ]
    denom <- 1 - lambda^(i - 1)
    # Sigma.hat = clambda * tcrossprod(atm1) + lambda * Sigma.hat #approx
    Sigma.hat <- (clambda/denom)*tcrossprod(atm1) + (lambda*(1 - lambda^(i - 2))/denom) * Sigma.hat #exact 
    invSigma.hat <- chol2inv(chol(Sigma.hat)) # invSigma.hat = solve(Sigma.hat)
    detSigma.hat <- det(Sigma.hat)
    llik <- llik - 0.5*(log(detSigma.hat) + crossprod(at,invSigma.hat) %*% at)
  }
  nllik <- -llik
  nllik
}

est.ewma <- function(lambda.0, innov) {
  out <- stats::optim(
    lambda.0, 
    nllik.ewma, 
    lower = 0.001, 
    upper = 0.999, 
    innov = innov, 
    method = "L-BFGS-B", 
    hessian = TRUE
  )
  lambda.hat <- out$par
  lambda.hat.se <- 1/sqrt(out$hessian)
  list(lambda.hat = lambda.hat, lambda.hat.se = lambda.hat.se)
}

est.ewma(0.2, as.matrix(x))

q <-  ewma(x, lambda = 0.01, nsigmas = 2.7)
summary(q)

N <- length(x)
group <- rep(1, N) 
LCL   <- rep(0, N) 
UCL   <- rep(0, N) 
  
for(i in 2:N) {
  if(i == 2) {
    start <- 1
    stop  <- 2
  }
  grpStats <- ewma(x[start:stop], lambda = 0.2, nsigmas = 3)
  LCL[start:stop] <- grpStats$limits[, 1]
  UCL[start:stop] <- grpStats$limits[, 2]
  cat("i =", i, "group =", group[i], "start =", start, "stop =", stop, "x =", x[i], "LCL = ", LCL[i], "UCL = ", UCL[i], "\n")
  if(x[i] < LCL[i] | x[i] > UCL[i]) {
    group[i] <- group[i - 1] + 1
    start <- i
    stop  <- start + 1
  } else {
    group[i] <- group[i - 1]
    stop   <- stop + 1
  }
  #if(stop == N) break
}

# need to keep LCL and UCL for each i

grpStats$limits
grpStats$limits[ , 1] # LCL
grpStats$limits[ , 2] # UCL

table(group)
cbind(x, group)


N <- length(x)
df <- data.frame(x = x)
df$group <- rep(1, N) 
df$start <- rep(1, N)
df$stop  <- rep(2, N)
df$LCL   <- rep(0, N) 
df$UCL   <- rep(0, N) 


for(i in 2:N) {
  
  # if(i == 2) {
  #   df$start[i] <- 1
  #   df$stop[i]  <- 2
  # }
  
  grpRng <- df$start[i]:df$stop[i]
  grpStats <- ewma(x[grpRng], lambda = 0.2, nsigmas = 3)
  print(grpStats$limits)
  df$LCL[grpRng] <- grpStats$limits[ , 1]
  df$UCL[grpRng] <- grpStats$limits[ , 2]
  
  # cat("i =", i, "group =", df$group[i], "start =", df$start[i], "stop =", df$stop[i], 
  #     "x =", df$x[i], "LCL = ", df$LCL[i], "UCL = ", df$UCL[i], "\n")
  print(df[i, ])
  
  
  if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
    cat("Change detected\n")
    df$group[i] <- df$group[i - 1] + 1
    df$start[i] <- i
    df$stop[i]  <- df$start[i] + 1
  } else {
    cat("No change detected\n")
    df$group[i] <- df$group[i - 1]
    df$stop[i]  <- df$stop[i] + 1
  }
  if(df$stop[i] == N) break
}



N <- length(x)
df <- data.frame(x = x)
df$start <- rep(1, N)
df$stop  <- rep(2, N)
df$LCL   <- rep(0, N) 
df$UCL   <- rep(0, N) 

for(i in 2:N) {
  
  # if(i == 2) {
  #   df$start[i] <- 1
  #   df$stop[i]  <- 2
  # }
  
  grpRng <- df$start[i]:df$stop[i]
  grpStats <- ewma(x[grpRng], lambda = 0.2, nsigmas = 3)
  print(grpStats$limits)
  df$LCL[grpRng] <- grpStats$limits[ , 1]
  df$UCL[grpRng] <- grpStats$limits[ , 2]
  
  # cat("i =", i, "group =", df$group[i], "start =", df$start[i], "stop =", df$stop[i], 
  #     "x =", df$x[i], "LCL = ", df$LCL[i], "UCL = ", df$UCL[i], "\n")
  print(df[i, ])
  if(df$stop[i] == N) break
  
  if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
    cat("Change detected\n")
    df$start[i + 1] <- df$stop[i]
    df$stop[i + 1] <- df$stop[i] + 1
  } else {
    cat("No change detected\n")
    df$start[i + 1] <- df$start[i]
    df$stop[i + 1]  <- df$stop[i] + 1
  }
}


N <- length(x)
df <- data.frame(x = x)
df$start <- rep(1, N)
df$stop  <- rep(2, N)
df$LCL   <- rep(0, N) 
df$UCL   <- rep(0, N)
df$y     <- rep(0, N)

for(i in 2:N) {

  grpRng <- df$start[i]:df$stop[i]
  grpStats <- ewma(x[grpRng], lambda = 0.2, nsigmas = 3)
  smooth <- ewmaSmooth(grpRng, x[grpRng], lambda = 0.2)
  #print(grpStats$limits)
  print(smooth$y)
  
  if(i == 2) {
    df$LCL[1] <- grpStats$limits[1, 1]
    df$UCL[1] <- grpStats$limits[1, 2]
    df$y[1]   <- smooth$y[1]
  }
  
  last <- length(grpStats$limits[, 1]) # last position in resulting object
  df$LCL[i] <- grpStats$limits[last, 1]
  df$UCL[i] <- grpStats$limits[last, 2]
  df$y[i]   <- smooth$y[last]
  
  #print(df[i, ])
  if(df$stop[i] == N) break
  
  if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
    #cat("Change detected\n")
    df$start[i + 1] <- df$stop[i]
    df$stop[i + 1] <- df$stop[i] + 1
  } else {
    #cat("No change detected\n")
    df$start[i + 1] <- df$start[i]
    df$stop[i + 1]  <- df$stop[i] + 1
  }
}

df

ggplot(data = df, aes(x = 1:15, y = x)) +
  geom_point(color = "black") +
  geom_line(color = "black") +
  geom_point(data = df, aes(x = 1:15, y = y), color = "blue") +
  geom_line(data = df, aes(x = 1:15, y = y), color = "blue") +
  geom_line(data = df, aes(x = 1:15, LCL), color = "red") +
  geom_line(data = df, aes(x = 1:15, UCL), color = "red") 


N <- length(x)
df <- data.frame(x = x)
df$start <- rep(1, N)
df$stop  <- rep(2, N)
df$LCL   <- rep(0, N) 
df$UCL   <- rep(0, N)
df$y     <- rep(0, N)
df$reset <- rep(0, N)

for(i in 2:N) {
  
  grpRng <- df$start[i]:df$stop[i]
  grpStats <- ewma(x[grpRng], lambda = 0.2, nsigmas = 3, plot = FALSE)
  smooth <- ewmaSmooth(grpRng, x[grpRng], lambda = 0.2)

  if(i == 2) {
    df$LCL[1] <- grpStats$limits[1, 1]
    df$UCL[1] <- grpStats$limits[1, 2]
    df$y[1]   <- smooth$y[1]
  }
  
  last <- length(grpStats$limits[, 1]) # last position in resulting object
  df$LCL[i] <- grpStats$limits[last, 1]
  df$UCL[i] <- grpStats$limits[last, 2]
  df$y[i]   <- smooth$y[last]
  
  if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
    df$reset[i] <- 1
  }    

  if(df$stop[i] == N) break
  
  if(df$reset[i] == 1) {
    df$start[i + 1] <- df$stop[i]
    df$stop[i + 1] <- df$stop[i] + 1
  } else {
    df$start[i + 1] <- df$start[i]
    df$stop[i + 1]  <- df$stop[i] + 1
  }
}

df

df$time <- 1:N

ggplot(data = df, aes(x = time, y = x)) +
  geom_ribbon(aes(x = time, ymin = LCL, ymax = UCL), fill = "grey85") +
  geom_point(color = "red") +
  geom_line(color = "red") +
  geom_point(data = df, aes(x = time, y = y), color = "black") +
  geom_line(data = df, aes(x = time, y = y), color = "black") +
  #geom_line(data = df, aes(x = time, LCL), color = "red") +
  #geom_line(data = df, aes(x = time, UCL), color = "red") +
  geom_vline(data = subset(df, reset == 1), aes(xintercept = time), color = "red", linetype = 2) + 
  theme_bw()


ewmaRT <- function(x, useLambda) {
  # apply 'ewma' function to data as if it was collected in Real Time
  
  N        <- length(x)
  df       <- data.frame(x = x)
  df$start <- rep(1, N)
  df$stop  <- rep(2, N)
  df$LCL   <- rep(0, N) 
  df$UCL   <- rep(0, N)
  df$y     <- rep(0, N)
  df$reset <- rep(0, N)
  df$time  <- 1:N

  for(i in 2:N) {
  
    grpRng   <- df$start[i]:df$stop[i]
    grpStats <- ewma(x[grpRng], lambda = useLambda, nsigmas = 3, plot = FALSE)
    smooth   <- ewmaSmooth(grpRng, x[grpRng], lambda = useLambda)
    print(str(smooth))
  
    if(i == 2) {
      df$LCL[1] <- grpStats$limits[1, 1]
      df$UCL[1] <- grpStats$limits[1, 2]
      df$y[1]   <- smooth$y[1]
    }
  
    last <- length(grpStats$limits[, 1]) # last position in resulting object
    df$LCL[i] <- grpStats$limits[last, 1]
    df$UCL[i] <- grpStats$limits[last, 2]
    df$y[i]   <- smooth$y[last]
  
    if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
      df$reset[i] <- 1
    }    
  
    if(df$stop[i] == N) break
  
    if(df$reset[i] == 1) {
      df$start[i + 1] <- df$stop[i]
      df$stop[i + 1]  <- df$stop[i] + 1
    } else {
      df$start[i + 1] <- df$start[i]
      df$stop[i + 1]  <- df$stop[i] + 1
    }
  }

  df
}

testdf <- ewmaRT(x, 0.35)

ggplot(data = testdf, aes(x = time, y = x)) +
  geom_ribbon(aes(x = time, ymin = LCL, ymax = UCL), fill = "grey85") +
  geom_point(color = "red") +
  geom_line(color = "red") +
  geom_point(data = df, aes(x = time, y = y), color = "black") +
  geom_line(data = df, aes(x = time, y = y), color = "black") +
  geom_vline(data = subset(testdf, reset == 1), aes(xintercept = time), color = "red", linetype = 2) + 
  theme_bw() +
  coord_cartesian(ylim = c(32, 35))


x <- 1:50
y <- rnorm(50, sin(x/5), 0.5)
plot(x,y)
lines(ewmaSmooth(x,y,lambda=0.1), col="red")
lines(ewmaSmooth(x,y,lambda=0.2), col="blue")
lines(ewmaSmooth(x,y,lambda=0.3), col="green")

str(ewmaSmooth(x,y,lambda=0.1))



ewmaRT <- function(x, useLambda) {
  # apply 'ewma' function to data as if it was collected in Real Time
  
  N        <- length(x)
  df       <- data.frame(x = x)
  df$start <- rep(1, N)
  df$stop  <- rep(2, N)
  df$LCL   <- rep(0, N) 
  df$UCL   <- rep(0, N)
  df$y     <- rep(0, N)
  df$reset <- rep(0, N)
  df$time  <- 1:N
  
  for(i in 2:N) {
    
    print(df[i, ])
    grpRng   <- df$start[i]:df$stop[i]
    print(grpRng)
    grpStats <- ewma(x[grpRng], lambda = useLambda, nsigmas = 3, plot = FALSE)
    smooth   <- ewmaSmooth(grpRng, x[grpRng], lambda = useLambda)
    print(str(smooth))
    
    if(i == 2) {
      df$LCL[1] <- grpStats$limits[1, 1]
      df$UCL[1] <- grpStats$limits[1, 2]
      df$y[1]   <- smooth$y[1]
    }
    
    last <- length(grpStats$limits[, 1]) # last position in resulting object
    df$LCL[i] <- grpStats$limits[last, 1]
    df$UCL[i] <- grpStats$limits[last, 2]
    df$y[i]   <- smooth$y[last]
    
    if(df$x[i] < df$LCL[i] || df$x[i] > df$UCL[i]) {
      df$reset[i] <- 1
    }    
    
    if(df$stop[i] == N) break
    
    if(df$reset[i] == 1) {
      df$start[i + 1] <- df$stop[i]
      df$stop[i + 1]  <- df$stop[i] + 1
    } else {
      df$start[i + 1] <- df$start[i]
      df$stop[i + 1]  <- df$stop[i] + 1
    }
  }
  
  df
}

testdf1 <- ewmaRT(x, 0.20)
testdf2 <- ewmaRT(x, 0.50)

ggplot(data = testdf1, aes(x = time, y = x)) +
  geom_ribbon(aes(x = time, ymin = LCL, ymax = UCL), fill = "grey85") +
  geom_point(color = "red") +
  geom_line(color = "red") +
  geom_point(data = testdf1, aes(x = time, y = y), color = "black") +
  geom_line(data = testdf1, aes(x = time, y = y), color = "black") +
  geom_vline(data = subset(testdf1, reset == 1), aes(xintercept = time), color = "red", linetype = 2) + 
  theme_bw() +
  coord_cartesian(ylim = c(32, 35))

ggplot(data = testdf2, aes(x = time, y = x)) +
  geom_ribbon(aes(x = time, ymin = LCL, ymax = UCL), fill = "grey85") +
  geom_point(color = "red") +
  geom_line(color = "red") +
  geom_point(data = testdf2, aes(x = time, y = y), color = "black") +
  geom_line(data = testdf2, aes(x = time, y = y), color = "black") +
  geom_vline(data = subset(testdf2, reset == 1), aes(xintercept = time), color = "red", linetype = 2) + 
  theme_bw() +
  coord_cartesian(ylim = c(32, 35))

ewmaRTplt <- function(df) {
  ggplot(data = df, aes(x = time, y = x)) +
    geom_ribbon(aes(x = time, ymin = LCL, ymax = UCL), fill = "grey85") +
    geom_point(color = "red") +
    geom_line(color = "red") +
    geom_point(aes(x = time, y = y), color = "black") +
    geom_line(aes(x = time, y = y), color = "black") +
    geom_vline(data = subset(df, reset == 1), aes(xintercept = time), color = "red", linetype = 2) + 
    theme_bw()
}

ewmaRTplt(testdf1)
ewmaRTplt(testdf2)


# https://people.orie.cornell.edu/davidr/SDAFE2/Rscripts/SDAFE2.R
# EWMA estimation functions 

nllik.ewma <- function(lambda, innov){
  clambda <- 1 - lambda
  Sigma.hat <- var(innov)
  invSigma.hat <- chol2inv(chol(Sigma.hat)) # invSigma.hat = solve(Sigma.hat)
  detSigma.hat <- det(Sigma.hat)
  llik <- -0.5*log(detSigma.hat) - 0.5*crossprod(innov[1,],invSigma.hat) %*% innov[1,]
  llik <- llik -0.5*log(detSigma.hat) - 0.5*crossprod(innov[2,], invSigma.hat) %*% innov[2,]
  n <- dim(innov)[1]
  for(i in 3:n){
    atm1 <- innov[(i - 1), ]
    at <- innov[i, ]
    denom <- 1 - lambda^(i - 1)
    # Sigma.hat = clambda * tcrossprod(atm1) + lambda * Sigma.hat #approx
    Sigma.hat <- (clambda/denom)*tcrossprod(atm1) + (lambda*(1 - lambda^(i - 2))/denom) * Sigma.hat #exact 
    invSigma.hat <- chol2inv(chol(Sigma.hat)) # invSigma.hat = solve(Sigma.hat)
    detSigma.hat <- det(Sigma.hat)
    llik <- llik - 0.5*(log(detSigma.hat) + crossprod(at,invSigma.hat) %*% at)
  }
  nllik <- -llik
  nllik
}

est.ewma <- function(lambda.0, innov){
  out <- stats::optim(lambda.0, nllik.ewma, lower = 0.001, upper = 0.999, innov = innov, method = "L-BFGS-B", hessian = TRUE)
  lambda.hat <- out$par
  lambda.hat.se <- 1/sqrt(out$hessian)
  list(lambda.hat = lambda.hat, lambda.hat.se = lambda.hat.se)
}

