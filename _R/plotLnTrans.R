x <- seq(0, 20, by = 0.1)
plot(x)
plot(x, log(x))
abline(h = 0)
abline(v = 1)

plot(x, log(log(x)))
abline(h = 0)
abline(v = 1)

plot(x, log(log(x) + 1))
abline(h = 0)
abline(v = 1)

plot(x, log(log(x + 1) + 1))
abline(h = 0)
abline(v = 1)

head(cbind(x, log(x), log(log(x))), 10)
head(cbind(x, log(x + 1), log(log(x + 1) + 1)), 10)
