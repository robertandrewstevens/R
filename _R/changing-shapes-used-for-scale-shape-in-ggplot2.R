# https://stackoverflow.com/questions/1478532/changing-shapes-used-for-scale-shape-in-ggplot2

df <- data.frame(x = c(0:129))

ggplot(df, aes(x = x %% 10, y = floor(x/10), shape = factor(x), colour = x, size = 10)) +
  geom_point() +
  scale_shape_manual(values = df$x) + 
  theme(legend.position = 'none') +
  scale_x_continuous(breaks = 0:10) + 
  scale_y_continuous(breaks = 0:12) +
  scale_colour_hue() + 
  scale_colour_gradientn(colours = rainbow(3))

df$x

# x %% 10 = 4 -> 94
# floor(x/10) = 9 -> 90-99

ggplot(data = subset(df, x == 94), aes(x = x %% 10, y = floor(x/10), shape = factor(x), colour = x, size = 10)) +
  geom_point() +
  scale_shape_manual(values = 94) + 
  theme(legend.position = 'none') +
  scale_x_continuous(breaks = 0:10) + 
  scale_y_continuous(breaks = 0:12) +
  scale_colour_hue() + 
  scale_colour_gradientn(colours = rainbow(3))

