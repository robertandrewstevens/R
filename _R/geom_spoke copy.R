# https://ggplot2.tidyverse.org/reference/geom_spoke.html

df <- expand.grid(x = 1:10, y=1:10)
df$angle <- runif(100, 0, 2*pi)
df$speed <- runif(100, 0, sqrt(0.1 * df$x))

ggplot(df, aes(x, y)) +
  geom_point() +
  geom_spoke(aes(angle = angle), radius = 0.5)

ggplot(df, aes(x, y)) +
  geom_point() +
  geom_spoke(aes(angle = angle, radius = speed))


ggplot(asHarvest[1:25, ], aes(lon, lat)) +
  geom_point() +
  geom_spoke(aes(angle = cb, radius = gpssp))

ggplot(asHarvest[1:25, ], aes(lon, lat)) +
  geom_point() +
  geom_spoke(aes(angle = cb, radius = traveledDistance))

ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(aes(angle = (cb - 90), radius = traveledDistance/100000000))

ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(aes(angle = (cb - 90)), radius = 1.247e-05)

ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(aes(angle = (360 - cb) + 180), radius = 1.247e-05)

# https://stackoverflow.com/questions/39173710/change-direction-of-arrows-in-geom-spoke


ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(
    aes(angle = 360 - cb + 180), 
    radius = 1.247e-05,
    arrow = arrow(ends = "last", length = unit(0.2, "cm"))
  )

ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(
    aes(angle = ((270 -  cb) %% 360) * pi / 180), 
    radius = 1.247e-05,
    arrow = arrow(ends = "first", length = unit(0.2, "cm")),
    color = "grey80"
  ) +
  theme_bw()

ggplot(asHarvest, aes(lon, lat)) +
  geom_point() +
  geom_spoke(
    aes(angle = ((90 -  cb) %% 360)*pi/180), 
    radius = 1.247e-05,
    arrow = arrow(length = unit(0.2, "cm")),
    color = "grey80"
  ) +
  theme_bw()
