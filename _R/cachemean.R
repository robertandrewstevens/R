makeVector <- function(x = numeric()) {
  m <- NULL
  set <- function(y) {
    x <<- y
    m <<- NULL
  }
  get <- function() x
  setmean <- function(mean) m <<- mean
  getmean <- function() m
  list(
    set = set, 
    get = get,
    setmean = setmean,
    getmean = getmean
  )
}

cachemean <- function(x, ...) {
  m <- x$getmean()
  if(!is.null(m)) {
    message("getting cached data")
    return(m)
  }
  data <- x$get()
  m <- mean(data, ...)
  x$setmean(m)
  m
}

set.seed(123)
v1 <- runif(10)
sv1 <- makeVector(v1)
cachemean(sv1)
cachemean(sv1)

set.seed(123)
v2 <- runif(10000)
sv2 <- makeVector(v2)
cachemean(sv2)
cachemean(sv2)
