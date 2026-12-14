# tseries: get.hist.quote() gives wrong result [closed]
# http://stackoverflow.com/questions/13522817/tseries-get-hist-quote-gives-wrong-result

require(tseries)
hq <- get.hist.quote(instrument="ROG.VX", start="2011-09-09", end="2012-03-28", quote="Close", provider="yahoo", drop=TRUE)
length(hq)
hq
plot(hq) # => constant
stopifnot(hq==138.3) # => constant 138.3

hq <- get.hist.quote(instrument="ROG.VX", start="2008-05-07", end="2013-05-07", provider="yahoo", drop=TRUE, quote = "AdjClose", compression="m")
length(hq)
hq
plot(hq) # => constant

# Answer 1

rog <- get.hist.quote(instrument="ROG.VX", start="2010-06-10", end="2012-03-28", provider="yahoo", drop=TRUE)
ibm <- get.hist.quote(instrument="ibm", start="2010-06-10", end="2012-03-28", provider="yahoo", drop=TRUE)
test<-merge(ibm, rog)
plot(test)