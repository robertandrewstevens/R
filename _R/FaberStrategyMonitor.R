# http://frozenquant.com/2013/12/using-r-markdown-to-monitor-a-faber-strategy-2/
# Using R Markdown to Monitor a Faber Strategy

# Faber Strategy Monitor

# This post was created in R using Markdown and posted directly to WordPress.

# It creates a table of data and a set of price charts for tracking funds used 
# in Mebane Faber's trend following strategy. 

# Data is gathered from Yahoo Finance using the API in the quantmod package, 
# then rendered into a web page using RStudio and knitr, with the help of googleVis 
# and ggplot2. 

# This particular implementation of the Faber strategy comes from his book 
# The Ivy Portfolio. 

# The program is to invest in a broad array of markets and buy individual ETFs 
# when the price of the ETF exceeds its 10-month moving average and sell 
# when it goes below. This particular example uses ten ETFs, two in each major 
# category (as shown in Table 9.2 of The Ivy Portfolio). 

# The table shows some basic information about each ETF, the current price versus
# the 10-month SMA, and the same price/SMA data as of the prior month end. 

# The chart is from the great package googleVis. 

# The default HTML viewer may not display the table correctly, so you may need to
# look at it using Chrome. Here is a chart using the Google Visualization API. 

# This was updated as of 12/26/2013 04:00:00. 

# You can click on the headings to resort the table, a nice feature of this package. 

# The code below shows how easy it is to create a nice table from a data frame.


