# Welcome to the Togaware Data Science Data Template ----
#
# Australian Weather Dataset.
# Data Preparation.
#
# File: 40_meta.R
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

#### META DATA --------------------------------

# Identify the input variables by name.

inputs <- setdiff(vars, target) %>% print()

# Identify the input variables by index.

inputi <- sapply(inputs, 
                 function(x) which(x == names(ds)), 
                 USE.NAMES=FALSE) %>% print()

# Record the number of observations.

nobs <- nrow(ds) %>% echo()

# Confirm various subset sizes.

dim(ds)         %>% echo()
dim(ds[vars])   %>% echo()
dim(ds[inputs]) %>% echo()
dim(ds[inputi]) %>% echo()

# Identify the numeric variables by index.

ds %>%
  sapply(is.numeric) %>%
  which() %>%
  intersect(inputi) %>%
  print() ->
numi

# Identify the numeric variables by name.

ds %>% 
  names() %>% 
  '['(numi) %>% 
  print() ->
numc

# Identify the categoric variables by index.

ds %>%
  sapply(is.factor) %>%
  which() %>%
  intersect(inputi) %>%
  print() ->
cati

# Identify the categoric variables by name.

ds %>% 
  names() %>% 
  '['(cati) %>% 
  print() ->
catc

