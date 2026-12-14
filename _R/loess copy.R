# Examples

with(cars, plot(dist ~ speed))
cars.lo <- loess(dist ~ speed, cars)
cars$fit <- predict(cars.lo, data.frame(speed = cars$speed), se = TRUE)$fit
with(cars, lines(speed, fit))

# to allow extrapolation
cars.lo2 <- loess(dist ~ speed, cars, control = loess.control(surface = "direct"))
cars$fit2 <- predict(cars.lo2, data.frame(speed = cars$speed), se = TRUE)$fit
with(cars, lines(speed, fit2, col = "red"))

loess
