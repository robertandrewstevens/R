# http://www.r-statistics.com/2013/03/write-ms-word-document-using-r-with-as-little-overhead-as-possible/

library(knitr)
knit2html("MoistureDependencyV6.1.Rmd")

# Run the first time to install the pandoc package
# installing/loading the package:
#if(!require(installr)) { install.packages("installr"); require(installr)} #load / install+load installr 
# Installing pandoc
#install.pandoc() 

FILE <- "MoistureDependencyV6.1"
system(paste0("pandoc -o ", FILE, ".docx ", FILE, ".md")) 

