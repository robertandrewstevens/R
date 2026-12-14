# http://stat.ethz.ch/R-manual/R-devel/library/splines/html/ns.html

# Generate a Basis Matrix for Natural Cubic Splines
# Examples

library(splines)
library(stats)
library(graphics)

ns(women$height, df = 5)
summary(fm1 <- lm(weight ~ ns(height, df = 5), data = women))

## To see what knots were selected
attr(terms(fm1), "predvars")

## example of safe prediction
plot(women, xlab = "Height (in)", ylab = "Weight (lb)")
ht <- seq(57, 73, length.out = 200)
lines(ht, predict(fm1, data.frame(height = ht)))
