###################################################
### chunk number 1: setup
###################################################
#line 16 "Chap-Multivariate.Rnw"
source('setup.R')
trellis.par.set(fontsize=list(text=10))


###################################################
### chunk number 2: read-swim
###################################################
#line 202 "Chap-Multivariate.Rnw"
swim = read.csv("http://www.macalester.edu/~kaplan/ISM/datasets/swim100m.csv")
levels(swim$sex) <- c('Women','Men')
swim.plot = function(col='black',show.legend=TRUE,...){
plot( time ~ year, pch=19-4*as.numeric(sex), cex=1.0,xlim=c(1899,2010),
     cex.lab=1.0, cex.axis=1.0,data=swim,xlab='Year',
     ylab='Time (secs)',col=col,...)
  if( show.legend) legend(1980,92, legend=c("Women","Men"),pch=c(17,15),cex=1.0)
}
swim.plot2 = function(show.legend=TRUE,...){
print(
xyplot( time ~ year, data=swim, groups=sex, 
	 xlim=c(1899,2010), 
	 xlab='Year',
     ylab='Time (secs)',
	 auto.key= if (show.legend) list(columns=2) else FALSE,
	 ...,
	 par.settings = list( superpose.symbol=list(pch=c(17,15)) )
	 )
  )
}


###################################################
### chunk number 3: swim-data-raw eval=FALSE
###################################################
## #line 227 "Chap-Multivariate.Rnw"
## swim.plot( )


###################################################
### chunk number 4: swim-data-raw2
###################################################
#line 233 "Chap-Multivariate.Rnw"
swim.plot2( )


###################################################
### chunk number 5: swim-data-1
###################################################
#line 251 "Chap-Multivariate.Rnw"
swim.mod.plot = function(form,dots=FALSE, lwd=4) {
  t = as.character(form)
  t = paste(t[c(2,1,3)],collapse=" ")
  foo = lm( form, dat=swim)
  swim.plot(col='gray', show.legend=FALSE,
            main=t)
  if (dots)
      points( foo$fitted ~ swim$year, pch=20, cex=1.7,col='black')
  else 
      abline(foo$coef, lwd=lwd)
}
swim.mod.plot(time ~ year)


###################################################
### chunk number 6: swim-data-1b
###################################################
#line 268 "Chap-Multivariate.Rnw"
swim.mod.plot2 = function(form, dots=FALSE, lwd=3, show.legend=FALSE,...){
  t = as.character(form)
  t = paste(t[c(2,1,3)],collapse=" ")
  model = lm( form, dat=swim )
  print(
  xyplot( time ~ year, data=swim, groups=sex, 
	 xlim=c(1899,2010), 
	 xlab='Year',
     ylab='Time (secs)',
	 main=t,
	 auto.key= if (show.legend) list(columns=2) else FALSE,
	 panel = function(x, y, ...) {
	 	panel.xyplot(x, y, col='gray', ...)
		if (dots) 
		  panel.points(x, fitted(model), cex=0.9, alpha=.8)
		else 
		  panel.abline(reg=model, lwd=lwd)
	 },
	 par.settings = list( superpose.symbol=list(pch=c(17,15)) ),
	 ...)
  )
}
swim.mod.plot2(time ~ year)


###################################################
### chunk number 7: swim-data-2
###################################################
#line 308 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ sex, dots=TRUE)


###################################################
### chunk number 8: swim-data-3
###################################################
#line 323 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ sex + year, dots=TRUE)


###################################################
### chunk number 9: swim-data-4
###################################################
#line 354 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ sex * year, dots=TRUE)


###################################################
### chunk number 10: swim-data-5
###################################################
#line 387 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ 1, dots=TRUE)


###################################################
### chunk number 11: swim-data-6
###################################################
#line 417 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ poly(year,2), dots=TRUE)


###################################################
### chunk number 12: swim-data-7
###################################################
#line 423 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ sex + poly(year,2), dots=TRUE)


###################################################
### chunk number 13: swim-data-8
###################################################
#line 429 "Chap-Multivariate.Rnw"
swim.mod.plot2(time ~ sex * poly(year,2), dots=TRUE)


###################################################
### chunk number 14: swim-coeffs1
###################################################
#line 479 "Chap-Multivariate.Rnw"
swim = read.csv("http://www.macalester.edu/~kaplan/ISM/datasets/swim100m.csv")


###################################################
### chunk number 15: redefine-print-lm
###################################################
#line 487 "Chap-Multivariate.Rnw"
print.lm = function (x, digits = max(3, getOption("digits") - 3), ...) 
{
#    cat("\nCall:\n", paste(deparse(x$call), sep = "\n", collapse = "\n"), 
#        "\n\n", sep = "")
    if (length(coef(x))) {
        cat("Coefficients:\n")
        print.default(format(coef(x), digits = digits), print.gap = 2, 
            quote = FALSE)
    }
    else cat("No coefficients\n")
    cat("\n")
    invisible(x)
}


###################################################
### chunk number 16: swim-coeffs2
###################################################
#line 506 "Chap-Multivariate.Rnw"
lm( time ~ 1, data=swim )


###################################################
### chunk number 17: 
###################################################
#line 513 "Chap-Multivariate.Rnw"
with( data=swim, mean(time) )


###################################################
### chunk number 18: swim-coeffs3
###################################################
#line 520 "Chap-Multivariate.Rnw"
lm( time ~ year, data=swim )


###################################################
### chunk number 19: swim-coeffs4
###################################################
#line 527 "Chap-Multivariate.Rnw"
lm( time ~ sex, data=swim )


###################################################
### chunk number 20: 
###################################################
#line 533 "Chap-Multivariate.Rnw"
mean( time ~ sex, data=swim )


###################################################
### chunk number 21: 
###################################################
#line 571 "Chap-Multivariate.Rnw"
lm( time ~ sex + year, data=swim )


###################################################
### chunk number 22: 
###################################################
#line 596 "Chap-Multivariate.Rnw"
mod1 = lm( time ~ year + sex + year:sex, data=swim )


###################################################
### chunk number 23: 
###################################################
#line 605 "Chap-Multivariate.Rnw"
mean( resid(mod1) )
sd( resid(mod1) )
var( fitted(mod1) )/var(swim$time) # R-squared
sum( fitted(mod1)^2 ) # sum of squares of the fitted
sum( resid(mod1)^2 ) # sum of squares of the residuals


###################################################
### chunk number 24:  eval=FALSE
###################################################
## #line 614 "Chap-Multivariate.Rnw"
## xyplot( fitted(mod1) ~ year, data=swim )


###################################################
### chunk number 25: swim-plot-mod7
###################################################
#line 618 "Chap-Multivariate.Rnw"
print(xyplot( fitted(mod1) ~ year, data=swim ))


###################################################
### chunk number 26: 
###################################################
#line 624 "Chap-Multivariate.Rnw"
predict( mod1, newdata=data.frame(year=2020, sex="F") )
predict( mod1, newdata=data.frame(year=2020, sex="M") )


###################################################
### chunk number 27: 
###################################################
#line 633 "Chap-Multivariate.Rnw"
s = do(100)* lm( time ~ year + sex + year:sex, data=resample(swim) )
sd(s)


###################################################
### chunk number 28: 
###################################################
#line 642 "Chap-Multivariate.Rnw"
confint(mod1, level=0.95)


###################################################
### chunk number 29: 
###################################################
#line 646 "Chap-Multivariate.Rnw"
anova(mod1)


###################################################
### chunk number 30: 
###################################################
#line 650 "Chap-Multivariate.Rnw"
summary(mod1)


###################################################
### chunk number 31: galton-data
###################################################
#line 684 "Chap-Multivariate.Rnw"
data(Galton)
head(Galton)


###################################################
### chunk number 32: 
###################################################
#line 694 "Chap-Multivariate.Rnw"
Galton$midparent = (Galton$father + 1.08*Galton$mother)/2
boys = subset(Galton, sex=="M")
with( boys, cor(midparent,height))


###################################################
### chunk number 33: 
###################################################
#line 716 "Chap-Multivariate.Rnw"
lm( height ~ father + sex, data=Galton )


###################################################
### chunk number 34: 
###################################################
#line 723 "Chap-Multivariate.Rnw"
summary( lm( height ~ sex + father + mother + nkids, data=Galton) )


