# title: postgresSnippetV1.0.R
# purpose: check PostgreSQL connection
# author: Matt Coventon, ISE
# date: July 19, 2017
# input:  
# output: 


#load libraries
install.packages('RPostgreSQL')
library(RPostgreSQL)
library(ggplot2)
library(maps)
library(ggmap)
library(colorRamps)
library(dplyr)

#db connection
pg <- dbDriver("PostgreSQL")
conn <- dbConnect(pg, user="harvest_analytics", password="p63kx2ja",
                  host="vngdha-db.cglvoomb5e2d.us-east-1.rds.amazonaws.com", 
                  port=5432, dbname="vngdha01")

vin_data <- dbGetQuery(conn, "select * from vin_data_2016")

field_epochs <- dbGetQuery(conn, "select * from session_epoch_log where data_year=2016 and field='ACROSS RD_POTTER'")
dim(field_epochs)
