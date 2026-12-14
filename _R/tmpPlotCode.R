  # remove fcih = NA and pro = NA
  rawData <- subset(rawData, !is.na(pro) & !is.na(fcih)) 
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # make sure no zeros in the data, since ln(0) = -Inf
  rawData <- subset(rawData, fcih != 0) # remove them
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
  
  # remove fcih values = 10 - messes with the fit
  rawData <- subset(rawData, fcih != 10) # remove them
  cat("Revised  data frame dimensions =", dim(rawData), "\n")
    
  print(table(rawData$crop, useNA = "ifany"))
  
  
  


        # make sure plots are not too big - otherwise takes too long to finish
        if(dim(subData)[1] > plotLimit) subData <- sample_n(subData, plotLimit)
        
        p <- ggplot(aes(x = pro, y = fcih), data = subData) +
          theme_bw() +
          stat_density2d(aes(fill = ..density..), n = 100, geom = "tile", contour = FALSE) +
          scale_fill_gradientn(colours = c("white", rev(clrs.hcl(100)))) +
          geom_line(aes(pro, fit, color = "50%") , size = 1) +  
          geom_line(aes(pro, lcb, color = "2.5%"), size = 1) +
          labs(title = plotTitle, x = "Productivity (t/h)", y = "Fuel Consumption In Harvest (l/t)") +
          scale_x_continuous(expand = c(0, 0)) +
          scale_y_continuous(expand = c(0, 0), lim = c(0, 20)) +
          theme(legend.title = element_blank())
        print(p)
        ggsave(file = paste0(plotFile, ".png"))
      
        histMin <- floor(with(subData, quantile(Distance, probs = 0.001, type = 6, na.rm = TRUE)))
        histMax <- ceiling(with(subData, quantile(Distance, probs = 0.99, type = 6, na.rm = TRUE)))
      
        subData$region <- as.factor(subData$region)
            
        p <- ggplot(subData, aes(x = Distance, group = region)) + 
          geom_density(aes(fill = region, color = region), alpha = 0.5) + 
          labs(title = plotTitle, x = "Distance") +
          geom_vline(xintercept = 0, color = "black") +
          scale_x_continuous(expand = c(0, 0), lim = c(histMin, histMax)) +
          scale_y_continuous(expand = c(0, 0))
        print(p)
        ggsave(file = paste0(plotFile, "Density.png"))
    
