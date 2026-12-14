#
# This is the server logic of a Shiny web application. You can run the 
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
# 
#    http://shiny.rstudio.com/
#

library(shiny)

# Define server logic required to draw a histogram
shinyServer(function(input, output) {
  
  output$costPlot <- renderPlot({
    
    # add libraries
    library(tidyverse)
    library(ggplot2)
    library(reshape2)
    
    k1 <- input$k1
    k2 <- input$k2
    
    df <- data.frame(i = 0:100)
    
    df <- df %>%
      dplyr::mutate(
        p = i/1000, 
        k = k1/(1 - p),
        Inspect_100 = k1 + k*p,
        Inspect_0 = p*(k2 + k),
        Difference = Inspect_100 - Inspect_0
      )
    
    plot_data <- melt(
      df[ , c("p", "Inspect_100", "Inspect_0", "Difference")], 
      id = c("p")
    )
    
    plot_data %>% 
      dplyr::rename(line = variable) %>%
      ggplot(aes(x = p, y = value, color = line)) +
      geom_line(size = 2) +
      geom_vline(xintercept = k1/k2, size = 2) +
      labs(
        title = "Cost of Inspection Policies: 0% or 100%",
        subtitle = paste(
          "If p < k1/k2 =", round(k1/k2, 4), "(black line), inspect 0%; otherwise, inspect 100%"
        ),
        x = "Proportion Defective (p)",
        y = "Cost ($)"
      )
  })
  
})
