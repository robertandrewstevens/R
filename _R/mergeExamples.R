# http://r.789695.n4.nabble.com/sum-two-columns-with-same-value-td906822.html

snag_totale <- data.frame(
  AREA = c(2, 3, 4, 5, 7),
  snag_ha = c(1.628128, 10.274249, 2.778503, 73.764307, 12.015985)
  )
snag_totale

log_totale <- data.frame(
  AREA = c(1, 2, 3, 4, 5, 6, 7),
  log_ha = c(22.29846, 17.16889, 48.80377, 144.18996, 70.30962, 61.81850, 13.24876)
  )
log_totale

## Method 1

tmp <- merge(snag_totale, log_totale, by="AREA")
tmp
tmp$sum <- tmp$snag_ha + tmp$log_ha
tmp

# AREA = 1 and 6 are missing, since they are not in snag_ha

tmp <- merge(snag_totale, log_totale, all = TRUE)
tmp
tmp$Sum <- rowSums(tmp[, -1], na.rm = TRUE) 
tmp 


## Method 2

# 1. using merge 

m <- merge(snag_totale, log_totale, all = TRUE) 
m
m[is.na(m)] <- 0 
m
m <- with(m, data.frame(AREA, sum = snag_ha + log_ha)) 
m

# 2. Use fact that AREA = 1:7 in log_totale 

sum_totale <- log_totale
sum_totale
names(sum_totale)[2] <- "sum"
sum_totale
sum_totale$sum[snag_totale$AREA] <- log_totale$log_ha[snag_totale$AREA] + snag_totale$snag_ha 
sum_totale

# 3. using merge.zoo 
# merge.zoo's fill=0 argument makes zero filling easier 

library(zoo) 

snag_zoo <- read.zoo(snag_totale)
snag_zoo
log_zoo <- read.zoo(log_totale)
log_zoo
z <- merge(snag_zoo, log_zoo, all = TRUE, fill = 0)
z
# produce zoo object: 
z.v <- z$snag_zoo + z$log_zoo 
z.v
# or produce data frame: 
z.df <- data.frame(AREA = time(z), sum = coredata(z$snag_zoo + z$log_zoo)) 
z.df


