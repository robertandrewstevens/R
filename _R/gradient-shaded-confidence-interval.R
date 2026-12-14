# http://stackoverflow.com/questions/14342060/gradient-shaded-confidence-interval

set.seed(1234)
md <- c(seq(0.01, 1, 0.01), rev(seq(0.01, 1, 0.01)))
cv <-  c(rev(seq(0.01, 1, 0.01)), seq(0.01, 1, 0.01))
rv <- rnorm (length(md), 0.1, 0.05)

df <- data.frame(x = 1:length(md),  F = md*2.5 + rv, L = md*2.5 - rv - cv, U = md*2.5 + rv + cv)
plot(df$x, df$F, ylim = c(0,4), type = "l")

polygon(c(df$x,rev(df$x)), c(df$L,rev(df$U)), col = "cadetblue", border = FALSE)
lines(df$x, df$F, lwd = 2)
#add red lines on borders of polygon
lines(df$x, df$U, col = "red", lty = 2)
lines(df$x, df$L, col = "red", lty = 2)

# also see http://www.alisonsinclair.ca/2011/03/shading-between-curves-in-r/

# The densregion() command in the denstrip package seems to do what you want. 
# A little adaptation from the example in its help page:

require(denstrip)

x   <- 1:10
nx  <- length(x)
est <- seq(0, 1, length = nx)^3
se  <- seq(0.7, 1.3, length.out = nx)/qnorm(0.975)
y   <- seq(-3, 3, length = 100)
z   <- matrix(nrow = nx, ncol = length(y))

for(i in 1:nx) z[i, ] <- dnorm(y, est[i], se[i])

plot(x, type = "n", ylim = c(-3, 3), xlab = "")
densregion(x, y, z)
lines(x, est, col = "white")

# http://teachpress.environmentalinformatics-marburg.de/2013/07/creating-publication-quality-graphs-in-r-7/

library(ggplot2)
library(RColorBrewer)

clrs.spec <- colorRampPalette(rev(brewer.pal(11, "Spectral")))
clrs.hcl <- function(n) {
  hcl(h = seq(230, 0, length.out = n), 
      c = 60, l = seq(10, 90, length.out = n), 
      fixup = TRUE)
}

example <- data.frame(x = x, y = y)

ggplot(aes(x = x, y = y), data = example) +
  geom_tile() +
  theme_bw() +
  stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
  scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
  stat_smooth(method = "lm", se = FALSE, colour = "black")

ggplot(aes(x = x, y = y), data = example) +
  theme_bw() +
  stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
  scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
  stat_smooth(method = "lm", se = FALSE, colour = "white") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))

ggplot(aes(x = x, y = F), data = df) +
  theme_bw() +
  stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
  scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
  stat_smooth(method = "lm", se = FALSE, colour = "white") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))

# apply to FCIH plots
