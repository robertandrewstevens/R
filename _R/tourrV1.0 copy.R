library(tourr)
library(ggvis)
library(shiny)

aps <- 2
fps <- 30

mat <- rescale(as.matrix(ggobiDF[1:3]))
tour <- new_tour(mat, grand_tour(), NULL)
start <- tour(0)

proj_data <- reactive({
  invalidateLater(1000 / fps, NULL);
  step <- tour(aps / fps)
  data.frame(center(mat %*% step$proj), 
             x1 = ggobiDF$logProd,
             x2 = ggobiDF$logRatio,
             SepLoss = ggobiDF$SepLoss
             )
})

proj_data %>% ggvis(~x1, ~x2, fill = ~SepLoss) %>%
  layer_points() %>%
  scale_numeric("logRatio") %>%
  scale_numeric("logProd") %>%
  set_options(duration = 0)

