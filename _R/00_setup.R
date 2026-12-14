# Welcome to the Togaware Data Science Data Template ----
#
# Australian Weather Dataset.
# General Setup.
#
# File: 00_setup.R
#
# This template provides a starting point for the 
# data scientist exploring a new dataset. By no means
# is it the end point of the data science journey.
# 
# This R script is automatically extracted from a knitr
# file with a .Rnw extension. That file includes a broader 
# narrative and explanation of the journey through our data.
# Before our own journey into literate programming we can
# make use of these R scripts as our templates for data science.
# 
# The template is under regular revision and improvement
# and is provided as is. It is published as an appendix to the 
# book, Quick Start Data Science in R from CRC Press (pending).
#
# Copyright (c) 2014-2016 Togaware.com
# Authored by and feedback to Graham.Williams@togaware.com
# License: Creative Commons Attribution-ShareAlike CC BY-SA 
#
# Version: 20161113T113628

#### R SETUP --------------------------------

# Load required packages from local library into R.

library(rattle)       # weatherAUS, normVarNames(), echo().
library(readr)        # Modern and efficient data reader.
library(dplyr)        # Wrangling: tbl_df(), group_by(), print(), glimpse().
library(magrittr)     # Pipe operator %>% %<>% %T>% equals().
library(lubridate)    # Dates and time.
library(tidyr)        # Tidy the dataset: gather().
library(stringi)      # String concat operator %s+%.
library(stringr)      # String manipulation: str_replace().
library(randomForest) # Impute missing values with na.roughfix()
library(FSelector)    # Feature selection: information.gain().
library(ggplot2)      # Visualise data.
library(tibble)       # Table data frame: rownames_to_column().
library(scales)       # Include commas in numbers.
library(xtable)       # Generate LaTeX tables.

