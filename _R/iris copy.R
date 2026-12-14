################################################################################################
# Introducing the iris data
################################################################################################
data(iris)
iris
summary(iris)
pairs(iris[,1:4],col=iris$Species)


################################################################################################
# Two ways to partition the data.
################################################################################################

# We can partition by species
bySpecies <- lapply(unique(iris$Species), function(x) {
    list(as.character(x), subset(iris, Species==x))
})
str(bySpecies)  #Key,Value pairs.
names(bySpecies) = lapply(bySpecies, function(kv) kv[[1]])  

# Or we can partition at random
nrow = nrow(iris)
set.seed(1234)
ind = sample(1:nrow)
ind = split(ind, rep(1:10, each= 15))
byRandom = lapply(ind, function(i) return(list(key="key", value=iris[i,])))



################################################################################################
# We now begin the Rhipe part of this script
# This will only run with machines that have Rhipe.
################################################################################################


library(Rhipe)
rhinit()
rhoptions(mapred = list(mapred.job.tracker='local'))  



# Load the data unto Hadoop
rhwrite(byRandom,"/tmp/byRandom")

################################################################################################
# How would recreate the "bySpecies" Key,Value pairs from byRandom using a MapReduce?
# This is reshaping the data or re-partitioning it. 
# Creating new subsets from ad-hoc subsets is one of the first steps of most analysis.
################################################################################################


map = expression({
	for(i in seq_along(map.values)){
		value = map.values[[i]]
		key = map.keys[[i]]
		value = as.matrix(value)   #avoid doing row ops on data.frames
		apply(value, 1, function(r) rhcollect(r[5], as.numeric(r[1:4])))
	}
})
reduce = bquote(expression(
	pre = {
		iris.names = .(colnames(iris)[-5])
		data = list()
		index = 1
	},
	reduce = {
		data[[index]] =  reduce.values  # why not append reduce.values to data?
		index = index + 1  
	},
	post = {
		data = do.call(rbind, unlist(data,recursive=FALSE))
		colnames(data) = iris.names
		rhcollect(reduce.key, data)
	}
))

# We could talk about some simple debugging here,too.  Remind me.
mr = rhmr(map=map, reduce=reduce, ifolder="/tmp/byRandom", ofolder="/tmp/bySpecies") #harmless warning here because of bquote
ex = rhex(mr,async=FALSE)


rhipe_bySpecies = rhread("/tmp/bySpecies")
names(rhipe_bySpecies) = sapply(rhipe_bySpecies, function(kv) kv[[1]])  #assign key to be name.
#can santity check the result
summary(bySpecies[["versicolor"]][[2]])
summary(rhipe_bySpecies[["versicolor"]][[2]])

################################################################################################
# To demo: how do we get iris col.names back into the reduce without typing them out by hand?
# Answer: bquote
################################################################################################



################################################################################################
# Queries by your key conditioning variables are easy.
# For example, mean petal length by iris type.
################################################################################################
map = expression({
	for(i in seq_along(map.values)){
		v <- map.values[[i]]
		k <- map.keys[[i]]
		rhcollect(k, mean(v[,"Petal.Length"]))
   }
})

mr = rhmr(map=map,ifolder="/tmp/bySpecies", ofolder="/tmp/meanbySpecies")
ex = rhex(mr,async=FALSE)
out = rhread("/tmp/meanbySpecies")
out
species = sapply(out, function(i) i[[1]])
mean = sapply(out,function(i) i[[2]])
result_bySpecies = data.frame(species = species, mean = mean, stringsAsFactors=FALSE)


################################################################################################
# Calculating the same mean petal.length starting from byRandom
################################################################################################


################################################################################################
# Your first combiner for mean values.
################################################################################################


################################################################################################
# Calculating the mean by species starting with byRandom efficiently using a combiner.
# If you don't use a combiner you basically have the same efficiency as reshaping the data (in the worst case)
# So how to avoid that?  Answer: combiner=TRUE and some care in the reduce.
################################################################################################

# The map begins much thesame as the reshaping to bySpecies map:
map = expression({
	for(i in seq_along(map.values)){
		value = map.values[[i]]
		key = map.keys[[i]]
		new.keys = value$Species
		petal.length = as.numeric(value$Petal.Length) 
		for(i in seq_along(new.keys)){
			rhcollect(new.keys[i], c(1,petal.length[i]))
		}
	}
})
# The reduce is different though
reduce = expression(
	pre = {
		count = 0
		accum = 0
	},
	reduce = {
		value.counts = sapply(reduce.values, function(v) v[1])
		value.accum = sapply(reduce.values, function(v) v[2])
		count = count + sum(value.counts)
		accum = accum + sum(value.accum)
		
	},
	post = {
		rhcollect(reduce.key, c(count,accum))
	}
)

mr = rhmr(map=map,reduce=reduce, combiner=TRUE, ifolder="/tmp/byRandom", ofolder="/tmp/meanbySpecies")
ex = rhex(mr,async=FALSE)

out = rhread("/tmp/meanbySpecies")
out
species = sapply(out, function(i) i[[1]])
counts = sapply(out,function(i) i[[2]][1])
accums = sapply(out, function(i) i[[2]][2])
result_byRandom = data.frame(species, mean = accums/counts)
result_byRandom
result_bySpecies


################################################################################################
#
# APPROXIMATIONS OF OBSERVED DISTRIBUTIONS
#
################################################################################################

kv =  bySpecies[[1]]
#Consider
hist(kv[[2]]$Petal.Length,main=kv[[1]])    #This represents learning about a marginal distribution in whatever way you want.

################################################################################################
# How to do this in MapReduce?
# This is a very common practice:
# Make the key have a rounded value of a variable and then count the occurences of that value.
# For example in the histogram you only needed bin counts and bin assignments.
# We can afford to just round to a small digit here, but the idea is the same.
################################################################################################

# This starts with an input of the bySpecies HDFS data.
# In an exercise we will consider how to modify this for the byRandom HDFS data.
map = expression({
	for(i in seq_along(map.values)){
		value = map.values[[i]]
		key = map.keys[[i]]

		tpetal.length = table(round(value[,"Petal.Length"],2))  #gives me at most about 180 values based on range.			
		petal.values  =names(tpetal.length)
		petal.counts = as.numeric(tpetal.length)
		for(i in seq_along(petal.counts)){
			rhcollect( c(key, petal.values[i]),  petal.counts[i])  #accidently left [i] on this the first time. Could be instructional to look at it.
		}
	}

})

# The reduce is now just a counting procedure.  Just like counting words.
reduce = expression(
	pre = {
		count = 0
	},
	reduce = {
		count = count + sum(unlist(reduce.values))
	},
	post = {
		rhcollect(reduce.key, count)
	}

)

mr = rhmr(map=map,reduce=reduce,  combiner=TRUE, ifolder="/tmp/bySpecies", ofolder="/tmp/petal.length")
ex = rhex(mr, async=FALSE)

out = rhread("/tmp/petal.length")
out 

# depending on your problem and your taste you might want to make the next problem a reduce.
keys = lapply(out, function(kv) kv[[1]])
keys = do.call(rbind, keys)
values = sapply(out, function(kv) kv[[2]])
data = data.frame(Species = keys[,1], Petal.Length = as.numeric(keys[,2]), count = values, stringsAsFactors=FALSE)


sdata = split(data, list(Species = data$Species))
sdata
# The easiest thing to do is often just to expand the counts into a vector via rep.
# Sometimes this is infeasiable in which case you often have to write your own visualizations.
Petal.Length = lapply(sdata, function(d) rep(d$Petal.Length, times=d$count))
Petal.Length
# From there visualizations proceed as normal.

# Take away:
# Using a table value in the key lets you bin data into counts.  From there you can approximate the observed univariate distribution.




