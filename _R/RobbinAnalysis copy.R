## Ebird Robbin Data

## These data come from the Cornell Laboratory of Ornithology's ebird reference
## data set. They are collected from amateur bird watchers around the country
## and amount to more than 70 million records.

# In this case, I've just extracted the data for Robbins in New York state for
# 2006 and 2007.

library('VGAM')

Robbin = read.table('RobbinData.txt',head=TRUE,sep=',')

dim(Robbin)
names(Robbin)

# These give position, year, month, day and time, the amount of time spent
# bird watching and the number of observers in the party along with the number
# of robbins seen.

# And just for fun we can plot where we have data

library(maps)
library(mapproj)
map('state','new.york')
points(mapproject(x=Robbin$Longitude,y=Robbin$Latitude))

# For the moment, though, I'm going to ignore Latitude and Longitude (these
# are likely to be important, but in complicated ways that we'll treat with
# gams).


# To deal with time we need some manipulation since we expect that time and
# day will both have cyclic effects. I'm going to parameterize this with
# sin and cos functions, but of course more complex models could be used
# and may be appropriate.

# First, for day, we'll calculate position within the year by adding day to
# the number of days already gone through in a month.

monthdays = cumsum(c(0,31,28,31,30,31,30,31,31,30,31,30))
JulianDay = monthdays[Robbin$MonthCollected] + Robbin$DayCollected

# Now I'll take trig functions with period 365 days.

sin.day = sin(2*pi*JulianDay/365)
cos.day = cos(2*pi*JulianDay/365)

# Then we'll do the same thing with time; this is given in hours.

sin.time = sin(2*pi*Robbin$TimeCollected/24)
cos.time = cos(2*pi*Robbin$TimeCollected/24)

# There are two variables that we'll start off by thinking of as effort offsets.
# These are the number of observers and the length of observation. This means
# the model will be interpreted as "Robbins per observer-hour".

observers = Robbin$NumberObservers
hours =  Robbin$DurationInHours

# Put this all together in a data set

NewRobbin = data.frame(Obs=Robbin$ObservationCount,
                       year=Robbin$YearCollected,
                       sin.day,cos.day,
                       sin.time,cos.time,
                       observers,hours)

# And build a model

mod1 = glm(Obs~.-observers-hours,family=poisson,offset=log(observers)+log(hours),data=NewRobbin)

summary(mod1)

par(mfrow=c(2,2))
plot(mod1)

# It looks like there's some fairly clear lack of fit (in fact this will hold for
# just about any parametric model you produce -- there's just too much data.

# But lets see if there are particular things we've missed.

d = residuals(mod1,'deviance')

par(mfrow=c(1,2))
plot(observers,d)
plot(hours,d)

# It looks like our effort variables also affect the outcome. Probably not surprising
# you'll get diminishing returns with more observers, and probably when you spend
# longer looking, too (so long as you don't keep counting the same individual bird).

mod2 =  glm(Obs~.,family=poisson,offset=log(observers)+log(hours),data=NewRobbin)
summary(mod2)

par(mfrow=c(2,2))
plot(mod2)

d = residuals(mod2,'deviance')

# This looks somewhat better, is it?

deviance(mod1)-deviance(mod2)

# Very much so, but there is still pretty substantial overdispersion (residual
# deviance is enormous); lots of lack of fit, too, but that's what comes of
# having 684 data points.

# Lets try a quasi-Poisson model

mod3 =  glm(Obs~.,family=quasipoisson,offset=log(observers)+log(hours),data=NewRobbin)
summary(mod3)

par(mfrow=c(2,2))
plot(mod3)

# In fact, the fit should be nearly identical to mod2, just different in the
# estimated standard deviations.

coef(mod2)-coef(mod3)

# The alternative model is a negative binomial. VGAM will fit this; of course we
# are in some sence hanging our hat on the probabilistic model here, but we
# should get tighter estimates of parameters.

library('VGAM')
mod4 =  vglm(Obs~.,family=negbinomial,offset=log(observers)+log(hours),data=NewRobbin)
summary(mod4)

# At this point we can't compare likelihoods, but we can look very roughly at
# the standard errors of the parameters.

sqrt(diag(vcov(mod3)))
sqrt(diag(vcov(mod4)))

# There are a couple of things wrong with this analysis. First, the parameters
# for mod3 and mod4 are different and they do affect the asymptotic covariance.

# Second, there are lots of ways of comparing covariances -- this is just
# the most simple minded and direct.

# Of course, given the lack of fit in the data, I don't trust any of this; they
# do at least give reasonably similar predictions:

plot(fitted(mod3),fitted(mod4))

# Since we are absorbing lack of fit into overdispersion, in some sence we're
# being conservative about the covariance of our parameters. It's not clear,
# however, that that necessarily compensates for bias.



library('mgcv')
Robbin$JulianDay = JulianDay

robbin.gam = gam(ObservationCount~s(Latitude,Longitude)+s(JulianDay)+s(TimeCollected)+DurationInHours+NumberObservers,
                    family=quasipoisson,offset=log(DurationInHours)+log(NumberObservers),data=Robbin)
                    
summary(robbin.gam)
plot(robbin.gam)

# Lets look at the spatial plot on the map; to do this will predict a "standard 
# observation" == Midnight on January 1 at a grid of latitude-longitude
# coordinates. 

Lats = seq(min(Robbin$Latitude), max(Robbin$Latitude),len=41)
Lons = seq(min(Robbin$Longitude), max(Robbin$Longitude),len=51)

X = cbind( rep(Lats,51),rep(Lons,1,each=41))

Robbin2 = data.frame(Latitude=X[,1],Longitude=X[,2],
                     JulianDay = rep(0,51*41),
                     TimeCollected=rep(0,51*41),
                     DurationInHours = rep(1,51*41),
                     NumberObservers = rep(1,51*41))
                     
geopreds = predict(robbin.gam,Robbin2)

library(maps)
library(mapproj)
contour(Lons,Lats,matrix(geopreds,51,41,byrow=TRUE))
map('state','new.york',add=TRUE,col=2,lwd=2)

points(mapproject(x=Robbin$Longitude,y=Robbin$Latitude))

                     

  