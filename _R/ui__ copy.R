#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
# 
#    http://shiny.rstudio.com/
#

library(shiny)

# Define UI for application that draws a histogram
shinyUI(fluidPage(
  
  # Application title
  titlePanel("Plan for Minimum Average Total Cost"),
  
  # Sidebar with a slider input for number of bins 
  sidebarLayout(
    sidebarPanel(
       sliderInput("k1",
                   "Cost to inspect one part (k1):",
                   min = 0,
                   max = 500,
                   value = 20),
       sliderInput("k2",
                   "Cost of failed part (k2 > k1):",
                   min = 0,
                   max = 1000,
                   value = 320)
    ),
    
    # Show a plot of the generated distribution
    mainPanel(
       plotOutput("costPlot")
    )
  )
))
