# http://stackoverflow.com/questions/14313285/ggplot2-theme-with-no-axes-or-grid


library(ggplot2, quietly = TRUE)

library(grid)
qplot(1:10, 1:10, geom="blank") +
  annotation_custom(grob=circleGrob(r=unit(1,"npc")), xmin=2, xmax=4, ymin=4, ymax=6) +
  annotation_custom(grob=circleGrob(r=unit(1,"npc")), xmin=2.75, xmax= 3.25, ymin=4.75, ymax=5.25)

x <- c(0.5, 0.5)
y <- c(0.5, 0.5)
dotSize <- c(1, 100)
dotColor <- c(1, 2)
plotDF <- data.frame(x, y, dotSize, dotColor)
qplot(x, y, data = plotDF, size = dotSize, color = dotColor, alpha = I(1/2))


dat = data.frame(x=0.5, y=0.5)
ggplot() + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=dat, size=50, shape = 1, color = "red") +
  geom_point(aes(x=x, y=y), data=dat, size=25, shape = 1, color = "green") +
  geom_point(aes(x=x, y=y), data=dat, size= 5, shape = 1, color = "blue") +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  labs(x = "", y = "")



ggplot() + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=dat, size=50, shape = 16, color = "red", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size=15, shape = 16, color = "green", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size= 2, shape = 16, color = "blue", alpha = I(1/3)) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Today", x=NULL, y=NULL)

ggplot() + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=dat, size=50, shape = 16, color = "red", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size=25, shape = 16, color = "green", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size=10, shape = 16, color = "blue", alpha = I(1/3)) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Transition", x=NULL, y=NULL)

ggplot() + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=dat, size=50, shape = 16, color = "red", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size=45, shape = 16, color = "green", alpha = I(1/3)) +
  geom_point(aes(x=x, y=y), data=dat, size=40, shape = 16, color = "blue", alpha = I(1/3)) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Vision", x=NULL, y=NULL)


Phase <- c(rep("Today", 3), rep("Transition", 3), rep("Vision", 3))
x = rep(0.5, length(Phase))
y = rep(0.5, length(Phase))
dotColor <- rep(c("red", "green", "blue"), 3)
dotSize <- c(50, 15, 2, 50, 25, 10, 50, 45, 40)
dotShape <- rep(16, length(Phase))
plotDF <- data.frame(Phase, x, y, dotColor, dotSize, dotShape)
qplot(x, y, data = plotDF, geom = "point", size = dotSize, 
      shape = 16, color = dotColor, alpha = I(1/3)) + 
  facet_wrap(~ Phase) +
  labs(x = NULL, y = NULL) +
  scale_fill_manual(values=Color) +
  theme(legend.position = "none") +
  theme(axis.text.y = element_blank()) +
  theme(aspect.ratio = 1)

ggplot() + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=plotDF, size=dotSize, shape = 16, color = dotColor, alpha = I(1/3)) +
  facet_wrap(~ Phase) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Vision", x=NULL, y=NULL)

qplot(x, y, data=plotDF, geom = "blank") + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(aes(x=x, y=y), data=plotDF, size=dotSize, shape = 16, color = dotColor, alpha = I(1/3)) +
  facet_wrap(~ Phase) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Vision", x=NULL, y=NULL)

qplot(x, y, data=plotDF, geom = "blank") + 
  scale_x_continuous(limits = c(0, 1)) +
  scale_y_continuous(limits = c(0, 1))+
  geom_point(size=dotSize, shape = 16, color = dotColor, alpha = I(1/3)) +
  facet_wrap(~ Phase) +
  theme(aspect.ratio=1) +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  theme(panel.background = element_blank()) +
  labs(title = "Vision", x=NULL, y=NULL)

plotDF

ggplot(plotDF,aes(x = x, y = y, colour = factor(dotColor))) +
  facet_wrap( ~ Phase) +
  geom_point(size = as.factor(dotSize), shape = as.factor(dotShape))

qplot(x, y, data = plotDF)
qplot(x, y, data = plotDF) + facet_wrap( ~ Phase)
qplot(x, y, data = plotDF, color = dotColor) + facet_wrap( ~ Phase)

Phase <- c(rep("Today", 3), rep("Transition", 3), rep("Vision", 3))
x = rep(0.5, length(Phase))
y = rep(0.5, length(Phase))
dotColor <- rep(c("red", "green", "blue"), 3)
dotSize <- c(100, 15, 2, 100, 25, 10, 100, 45, 40)
dotShape <- rep(16, length(Phase))
plotDF <- data.frame(Phase, x, y, dotColor, dotSize, dotShape)
qplot(x, y, data = plotDF, color = dotColor, size = dotSize) + facet_wrap( ~ Phase)



p <- ggplot(plotDF, aes(x = x, y = x))
p + geom_point()
p + geom_point() + facet_wrap( ~ Phase)

p + geom_point(pch = 21, size = 8, fill = I("darkorchid1")) + facet_wrap( ~ Phase)
#p + geom_point(pch = 21, size = dotSize, fill = I("darkorchid1")) + facet_wrap( ~ Phase)
#p + geom_point(pch = 21, size = 8, color = dotColor) + facet_wrap( ~ Phase)

p + geom_point(aes(size = dotSize), pch = 21) + facet_wrap( ~ Phase)

p + geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE) +
   scale_size_continuous(range = c(1, 40)) +
  facet_wrap( ~ Phase)

p + geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE) +
  scale_size_continuous(range = c(1, 40)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor)

p + geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE) +
  scale_size_continuous(range = c(1, 40)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor) +
  scale_fill_manual(values = dotColor)

p + geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE, alpha = I(1/3)) +
  scale_size_continuous(range = c(1, 40)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor) +
  scale_fill_manual(values = dotColor)


Phase <- c(rep("Today", 3), rep("Transition", 3), rep("Vision", 3))
x = rep(0.5, length(Phase))
y = rep(0.5, length(Phase))
dotColor <- rep(c("blue", "green", "red"), 3)
dotSize <- c(100, 20, 2, 100, 35, 10, 100, 75, 40)
dotShape <- rep(16, length(Phase))
plotDF <- data.frame(Phase, x, y, dotColor, dotSize, dotShape)
ggplot(plotDF, aes(x = x, y = y)) + 
  geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE, alpha = I(1/3)) +
  scale_size_continuous(range = c(1, 25)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor) + 
  #scale_fill_manual(values = dotColor) +
  theme(aspect.ratio=1) + 
  theme(legend.position = "none") +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  labs(x = NULL, y = NULL)


Phase <- c(rep("Today", 3), rep("Transition", 3), rep("Vision", 3))
x = rep(0.5, length(Phase))
y = rep(0.5, length(Phase))
dotColor <- rep(c("blue", "green", "red"), 3)
dotSize <- c(100, 20, 2, 200, 35, 10, 300, 75, 40)
dotShape <- rep(16, length(Phase))
plotDF <- data.frame(Phase, x, y, dotColor, dotSize, dotShape)
ggplot(plotDF, aes(x = x, y = y)) + 
  geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE, alpha = I(1/3)) +
  scale_size_continuous(range = c(1, 75)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor) + 
  #scale_fill_manual(values = dotColor) +
  theme(aspect.ratio=1) + 
  theme(legend.position = "none") +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  labs(x = NULL, y = NULL)

Phase <- c(rep("Today", 3), rep("Transition", 3), rep("Vision", 3))
x = rep(0.5, length(Phase))
y = rep(0.5, length(Phase))
dotColor <- rep(c("blue", "green", "red"), 3)
dotSize <- c(100, 20, 2, 200, 75, 50, 300, 150, 100)
dotShape <- rep(16, length(Phase))
plotDF <- data.frame(Phase, x, y, dotColor, dotSize, dotShape)
ggplot(plotDF, aes(x = x, y = y)) + 
  geom_point(aes(size = dotSize), pch = 21, show_guide = FALSE, alpha = I(1/3)) +
  scale_size_continuous(range = c(1, 75)) +
  facet_wrap( ~ Phase) +
  aes(fill = dotColor) + 
  #scale_fill_manual(values = dotColor) +
  theme(aspect.ratio=1) + 
  theme(legend.position = "none") +
  theme(axis.text.x = element_blank()) +
  theme(axis.text.y = element_blank()) +
  theme(axis.ticks = element_blank()) +
  theme(line = element_blank()) +
  labs(x = NULL, y = NULL)

# When you zoom to crop, it seems to change the size of the bubbles!
# Try saving as a BMP then crop?  No, BMP sucked
# pdf looked much bettr, but the circle expanded beyond the boxes!
# Is there any easy way to remove the black boarders?