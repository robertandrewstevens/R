# Welcome to the Togaware Data Science Data Template ----
#
# Australian Weather Dataset.
# Data Ingestion.
#
# File: 10_ingest.R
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

#### DATA INGESTION --------------------------------

# Identify the source location of the dataset.

dspath <- "C:/Users/graham/Projects/weatherAUS.csv"
dspath <- "~/projects/weatherAUS.csv"
dspath <- "http://rattle.togaware.com/weatherAUS.csv"

# Ingest the dataset.

weatherAUS <- read_csv(file=dspath)

# Name the dataset.

dsname <- "weatherAUS"

# Prepare the dataset for usage with our template.

ds <- get(dsname)
glimpse(ds)

# Save the dataset to disk as a binary R Data for backup.

fpath <- "data"
fname <- file.path(fpath, dsname %s+% ".RData")
if (! dir.exists(fpath)) dir.create(fpath)
save(weatherAUS, file=fname)

# Remove the original dataset to save on memory.

rm(weatherAUS)

# Test the loading of the saved dataset.

load(fname) %>% print()

# Cleanup to save on memory.

rm(weatherAUS)

