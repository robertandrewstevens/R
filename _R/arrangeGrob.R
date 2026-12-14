# https://cran.r-project.org/web/packages/gridExtra/vignettes/arrangeGrob.html

library(gridExtra)
library(grid)
library(ggplot2)
library(lattice)

p <- qplot(1,1)
p2 <- xyplot(1~1)
r <- rectGrob(gp=gpar(fill="grey90"))
t <- textGrob("text")

grid.arrange(t, p, p2, r, ncol=2)


