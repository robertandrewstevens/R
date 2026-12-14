# Copyright (C) 2009, REvolution Computing
# This script contains a set of prototype functions that
# replace the following functions in the ipred package:
# cv.numeric
# ...
# The replacements use foreach and can take advantage
# of parallel computing backends registered with %dopar%.
# 
# Source the script to load the ipred package with the
# new functions.
#
# The script is designed to speed up some ipred functions
# when parallel backends are available. It's also intended to 
# provide an illustration of one simple approach to selectively
# adding parallel routines to existing packages in a way
# that is easy to experiment with and test.
#
# Simply source this file to load the ipred package and
# replace the numeric cross-validation function with the
# parallel version shown below.
#
# The following simple example tests the new code 
# (without setting up a parallel back-end):
#
# source ('cvx.R')
# data (BostonHousing)
# print(errorest(medv ~ ., data=BostonHousing, model=lm, 
#                 est.para=control.errorest(random=FALSE)))
# 
# See ?errorest for more examples.
#
#
# 1. Load required packages.
require ('foreach')
require ('ipred')

# 2. Unlock the target function name bindings in the package
#    environment to facilitate their replacement.
e <- environment (cv)
unlockBinding ('cv.numeric', e)

# 3. Define replacement functions and any ancillary functions
#    that they may require. In this example, we define a custom
#    combine function and its helper used by foreach.

# The following utility routine expands the prediction values
# 'x' defined on the index set 'I' over a vector of length 'N.'
cv.numeric.combine.helper <- function (x, I, N)
{
  z <- rep(0,N) 
  z[sort(I)] <- x
  return (z)
}

# The custom foreach combine function appears below. 
# INPUT
# Lists x and y with fields:
# pred
# tindx
# N
# models 
# OUTPUT
# A list with the fields defined above.

cv.numeric.combine <- function (x, y)
{
  list (
    pred=(cv.numeric.combine.helper(x$pred, x$tindx, x$N) + 
          cv.numeric.combine.helper(y$pred, y$tindx, y$N)),
    tindx=1:(x$N),
    N=x$N,
    models=list(x$models, y$models)
  )
} 

# 4. Adjust the original function to use foreach:
# (we retain the replaced code but commented it out.)
cv.numeric <- function(y, formula, data, model, predict, k=10, random=TRUE,
                       predictions=NULL, strat=NULL, getmodels=NULL, 
                       list.tindx = NULL, ...) 
{
  # k-fold cross-validation of mean squared error 
  if (!is.data.frame(data)) stop("data is not of class data.frame")
  if (is.null(predictions)) predictions <- FALSE
  if (is.null(getmodels)) getmodels <- FALSE   
  N <- length(y)
  USEPM <- FALSE
  # determine an appropriate splitting for the sample size into
  # k roughly equally sized parts

  a <- kfoldcv(k, N)
  # to reproduce results, either use `set.seed' or a fixed partition of
  # the samples
  if (random)
    myindx <- sample(1:N, N)
  else
    myindx <- 1:N
  nindx <- 1:N
  
  if (getmodels)
    models <- vector(k, mode="list")

#  allpred <- rep(0, N)
#  for(i in 1:k) {
   result <- foreach (i=1:k, .combine='cv.numeric.combine') %dopar% {
    if(!is.null(list.tindx)) {
      tindx <- list.tindx[[i]]
    } else {
      if (i > 1)
        tindx <- myindx[(sum(a[1:(i-1)])+1):sum(a[1:i])]
      else
        tindx <- myindx[1:a[1]]
    }
    folddata <- subset(data, !(nindx %in% tindx))
    mymodel <- model(formula, data=folddata, ...)
#    if (getmodels) models[[i]] <- mymodel

    # check of mymodel is a function which should be used instead of
    # predict
    if (is.function(mymodel)) {   
      if(!is.null(predict) & i == 1) 
        warning("model returns a function and predict is specified, using models output")
      predict <- mymodel  
      USEPM <- TRUE  
    }  

    outfolddata <- subset(data, nindx %in% tindx)
    if (USEPM)
      pred <- predict(newdata=outfolddata)
    else
      pred <- predict(mymodel, newdata = outfolddata)
    if (!is.numeric(pred)) stop("predict does not return numerical values")
#    allpred[sort(tindx)] <- pred

    list(N=N, tindx=tindx, pred=pred, models=mymodel)

  }
  allpred <- result$pred
  err <- sqrt(mean((allpred - y)^2, na.rm = TRUE))
  if (predictions)
    RET <- list(error = err, k = k, predictions=allpred)
  else
    RET <- list(error = err, k = k)
  if (getmodels) 
    RET <- c(RET, models=result$models)
#    RET <- c(RET, models=list(models))
  class(RET) <- "cvreg" 
  RET  
}

# 5. Replace the original cv.numeric function name binding
# with the new function defined above.
assign ('cv.numeric', cv.numeric, e)
