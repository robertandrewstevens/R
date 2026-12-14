



subData <- subset(dataName, model == "S660" &  crop == "Corn")

# remove yield = NA and pro = NA
subData <- subset(subData, !is.na(pro) & !is.na(yield)) 
cat("After removing NA, data frame dimensions =", dim(subData), "\n")
  
# remove yield = 0
subData <- subset(subData, yield > 0) 
cat("After removing yield = 0, data frame dimensions =", dim(subData), "\n")
  
# remove pro = 0
subData  <- subset(subData, pro > 0) 
cat("After removing pro = 0, data frame dimensions =", dim(subData), "\n")
  
# remove yield = 20
subData <- subset(subData, yield < 20) 
cat("After removing yield = 20, data frame dimensions =", dim(subData), "\n")
  


subAvas <- with(subData, avas(yield, pro))


max(subAvas$tx) # 0.8538274
subAvas$x[which.max(subAvas$tx)] # 20 (no change point - but different answer than before!)
          
cpt <- round(subData$yield[which.max(subAvas$tx)], 2)
cat("\nChange Point =", cpt, "\n")

avasDF <- data.frame(x  = subAvas$x[1, ], 
                     tx = subAvas$tx[ , 1], 
                     y  = subAvas$y, 
                     ty = subAvas$ty)

with(avasDF, plot(x, tx)) # clearly a change in slope, need to ID point where that occurs
abline(lm(avasDF$tx ~ avasDF$x), col = "red")

str(avasDF)

# need to look at change in slope?  Point of inflexion?  Min of inflexion or tx?
#Simple method is to fit a stright line and find point with max residual - no
# numerically - dy/dx?

avasDF$dx <- c(0, diff(avasDF$x))
avasDF$dtx <- c(0, diff(avasDF$tx))
avasDF$dtxdx <- with(avasDF, dtx/dx)

with(avasDF, plot(x, dtxdx)) # 

max(avasDF$dtxdx, na.rm = TRUE)
max(abs(avasDF$dtxdx), na.rm = TRUE)

cpt <- avasDF$x[which.max(abs(avasDF$dtxdx))]

ggplot(data = avasDF, aes(x = x, y = tx)) +
  theme_bw() +
  geom_point(alpha = I(1/4), size = I(1/4), color = "grey") +
  geom_vline(xintercept = cpt, color = "black", size = 0.25) +
  labs(title = paste("Change Point at", cpt), x = "yield", y = "recommended transform for yield") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))

str(subData)

fit.glm <- glm(pro ~ yield, data = subData, family = poisson())
summary(fit.glm)

subData$fit <- predict(fit.glm, newdata = data.frame(yield = subData$yield), type = "response")

ggplot(data = subData, aes(x = yield, y = pro)) +
  theme_bw() +
  geom_point(alpha = I(1/4), size = I(1/4), color = "grey") +
  geom_line(data = subData, aes(x = yield, y = fit), color = "red") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))
