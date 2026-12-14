# http://stackoverflow.com/questions/13242436/label-size-in-directlabels-geom-dl

library(ggplot2)
library(directlabels)

dat = data.frame(x = 1:10, y = 1:10, z = letters[1:10])

ggplot(dat, aes(x, y)) +
  geom_point() +
  geom_dl(aes(label = z), list(cex = 2, rot = -45, hjust = -.5))

ggplot(dat, aes(x, y)) +
  geom_point() +
  geom_dl(aes(label = z), list("smart.grid", cex = 2))

png("dlex.png", width=1024, height=768)
#p <- ggplot(plotDf, aes(x=StDev, y=Mean, label=Asset)) + 
p <- ggplot(dat, aes(x, y)) +
  geom_point() +
  geom_dl(aes(label = z), list("smart.grid", cex = 2))
print(p)
dev.off()