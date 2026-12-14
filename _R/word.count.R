################################################################################################
# I usually begin new jobs by getting some values that I will need to learn to manipulate.

fin = file("/usr/lib64/R/NEWS","r")
map.values = as.list(readLines(fin))
head(map.values)

# For text documents. map.keys are byte offset to the start of lines and map.values are the text lines.
# We want to count words in this example.

map.values = as.character(map.values) 
head(map.values)  #map.values is now a vector of characters.
map.values = unlist(strsplit(map.values,"[^a-zA-Z]+"))
map.values = map.values[1:500]
for(v in map.values){
	if(nchar(v) == 0)
		next
	print(v)
}

################################################################################################
# So now that we think we can work with a text line how to get the file on the HDFS?
################################################################################################

rhput("/usr/lib64/R/NEWS","/tmp/NEWS")  #source, dest

################################################################################################
# At this point I think I can map a word to a count.
################################################################################################


map = expression({
	map.values = as.character(map.values) 
	map.values = unlist(strsplit(map.values,"[^a-zA-Z]+"))
	if(length(map.values) != 0){
		for(v in map.values){
			if(nchar(v) == 0)
				next
			rhcollect(v, 1)
		}
	}
})


################################################################################################
# Our first reduce with meaning.
################################################################################################


reduce = expression(
	pre={
		# RUNS BEFORE EACH KEY CHANGE
		count = 0
	},
	reduce={
		# RUNS UNTIL KEY HAS NO NEW VALUES
		count = count + sum(unlist(reduce.values))
	},
	post = {
		# RUNS AFTER WE HAVE SEEN EVERY VALUE FOR A KEY.
		rhcollect(reduce.key, count)
	}
)



library(Rhipe)
rhinit()
rhoptions(mapred = list(mapred.job.tracker='local'))  

mr = rhmr(map=map, reduce=reduce,combiner=TRUE, ifolder="/tmp/NEWS", ofolder="/tmp/wordcount", inout=c("text","seq")) #new arg inout
ex = rhex(mr, async=FALSE)

wordcounts = rhread("/tmp/wordcount")
words = sapply(wordcounts, function(kv) kv[[1]])
counts = sapply(wordcounts,function(kv) kv[[2]])
data = data.frame(words=words,counts=counts, stringsAsFactors=FALSE)
order = order(data$counts,decreasing=TRUE)
data = data[order,]
head(data)

