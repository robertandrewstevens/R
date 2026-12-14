################################################################################################
# No Paralellization
################################################################################################


# An illustration of Monte Carlo simulation of pi #
plot(cos(1:10000*2*pi/10000),sin(1:10000*2*pi/10000),type="l",xlim=c(0,1),ylim=c(0,1),xlab="X", ylab="Y")
abline(v=0,col="blue")
abline(v=1,col="blue")
abline(h=0, col="blue")
abline(h=1,col="blue")

set.seed(1234)
N = 1000
x = runif(N)
y = runif(N)
hit = x^2 + y^2 < 1
points(x,y,col=hit+1)
hits = sum(hit)
prop.hits = hits/N
#E(prop.hits) = pi/4
pi.hat = 4*prop.hits
pi.hat - pi


data = 1:50
map = function(value){
	cat("Working",value,"\n")
	set.seed(value)
	N = 1000000
	x = runif(N)
	y = runif(N)
	hit = x^2 + y^2 < 1
	hits = sum(hit)
	pi.hat = 4*hits/N
	return(pi.hat)
}

system.time({ result_l = lapply(data,map) })
result_l = unlist(result_l)
result_l
pi_hat_l = mean(result_l)
pi_hat_l - pi


################################################################################################
# Parallelization with mclapply
# This code section doesn't work on the Virtual Machine
################################################################################################


library(parallel)
system.time({ result_mcl = mclapply(data,map) })
result_mcl = unlist(result_mcl)
pi_hat_mcl = mean(result_mcl)
pi_hat_mcl - pi

pi_hat_l == pi_hat_mcl

all(result_mcl == result_l)




################################################################################################
# Parallization Via Rhipe
# This code will only work on a machine with Hadoop installed and Rhipe installed.
################################################################################################

library(Rhipe)
rhinit()
rhoptions(mapred = list(mapred.job.tracker='local'))  

map.values = as.list(data)
rhwrite(map.values, "/tmp/monte.carlo.pi.input")   #Place data on hdfs
test = rhread("/tmp/monte.carlo.pi.input")		   #Read data back from hdfs and see what we got.

################################################################################################
# map.values has changed. It was a list.  In pairs it is a list of pairs.
# Key, Value pairs
# eg
################################################################################################
map.values[[1]]
test[[1]]
map.values[[2]]
test[[2]]


################################################################################################
# Your first Rhipe Map is the old function map inside of an expression and a for loop (could be lapply)
################################################################################################


map.expression = expression({
	#cat("Working",value,"\n")
	for( i in seq_along(map.values)){
		key = map.keys[[i]]
		value = map.values[[i]]
		set.seed(value)
		N = 1000000
		x = runif(N)
		y = runif(N)
		hit = x^2 + y^2 < 1
		hits = sum(hit)
		pi.hat = 4*hits/N
		rhcollect(value,pi.hat)
	}
})

################################################################################################
# Execute it on Hadoop
################################################################################################


ex = rhex(rhmr(map = map.expression, ifolder="/tmp/monte.carlo.pi.input", ofolder="/tmp/monte.carlo.pi.output"), async=FALSE)
result_rhipe = rhread("/tmp/monte.carlo.pi.output")

# result_rhipe is Key,Value pairs again consider
result_rhipe[[1]]
# Can extract the values with
result_rhipe = sapply(result_rhipe, function(r) r[[2]])
# Nothing has changed.  Consider:
all(result_rhipe == result_mcl)
all(result_rhipe == result_l)


# We still have to do a recombine of the results to get our final estimate:
pi_hat_rhipe = sum(result_rhipe)/length(result_rhipe)
pi_hat_mcl - pi



################################################################################################
# The idea of a combining information extracted from a Map is so common using Hadoop it has a name... 
# Reduce
# MapReduce
################################################################################################


################################################################################################
# Rhipe Monte Carlo Simulation of Pi
# WITH REDUCE
################################################################################################

# Map Expression gets a change in rhcollect


map.expression = expression({
	#cat("Working",value,"\n")
	for( i in seq_along(map.values)){
		key = map.keys[[i]]
		value = map.values[[i]]
		set.seed(value)
		N = 1000000
		x = runif(N)
		y = runif(N)
		hit = x^2 + y^2 < 1
		hits = sum(hit)
		pi.hat = 4*hits/N
		rhcollect("key",pi.hat)
	}
})

################################################################################################
# And now your first reduce expression.
################################################################################################


reduce.expression = expression(
	pre = {
		accum = 0
		count = 0
	},
	reduce = {
		accum = accum + sum(unlist(reduce.values))
		count = count + length(reduce.values)
	},
	post = {
		mean_pi.hat = accum/count
		rhcollect(reduce.key, mean_pi.hat )
	}
)
	

ex = rhex(rhmr(map = map.expression, reduce=reduce.expression, ifolder="/tmp/monte.carlo.pi.input", ofolder="/tmp/monte.carlo.pi.output"), async=FALSE)

result_rhipe = rhread("/tmp/monte.carlo.pi.output")
result_rhipe




