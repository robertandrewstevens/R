######## Parameter Estimation in Parametric Model #########
library(survival)
library(KMsurv)

#### Estimation and Inference for Weibull Regression Model ###

### Example 12. 1 on page 397, only for allo group ###
data(alloauto)
attach(alloauto)
# check the variable names in the dataset
alloauto[1,]
# fit a Weibull model for allo group
eg121=survreg(Surv(time,delta)~1,data=alloauto[type==1,],dist='weibull')
summary(eg121)
# check the possible output or functions related with "survreg" function 
?survreg.object
# get variance-covariance estimation
eg121$var
# Note that the default covariance matrix in R is for log(scale) but not scale parameter.
varscale=eg121$var[2,2]*eg121$scale^2
covscale=eg121$var[1,2]*eg121$scale
temp=matrix(c(eg121$var[1,1],covscale,covscale,varscale),ncol=2,nrow=2)
temp


# For transformed parameters
lambda=exp(-eg121$coef/eg121$scale)
alpha=1/eg121$scale
# Based on equation (12.2.7) and (12.2.8) to get the variance of the transformed parameters
varlam=exp(-2*eg121$coef/eg121$scale)*
	(eg121$var[1,1]/eg121$scale^2+eg121$coef^2*varscale/eg121$scale^4-
		2*eg121$coef*covscale/eg121$scale^3)
varalp=varscale/eg121$scale^4
covlamalp=exp(-eg121$coef/eg121$scale)*
	  (covscale/eg121$scale^3-eg121$coef*varscale/eg121$scale^4)
temp=matrix(c(varlam,covlamalp,covlamalp,varalp),ncol=2,nrow=2)
print(temp,digits=2)

detach(alloauto)

### Example 12. 2, Table 12.1 and Table 12.2 on page 399- 400.
data(larynx)
names(larynx)
larynx$Z1 = 1*(larynx$stage==2)
larynx$Z2 = 1*(larynx$stage==3)
larynx$Z3 = 1*(larynx$stage==4)
larynx$Z4 = larynx$age

eg122=survreg(Surv(time,delta) ~ Z1+Z2+Z3+Z4,dist="weibull",data=larynx)
summary(eg122)
varscale=eg122$var[6,6]*eg122$scale^2
covscale=eg122$var[1,6]*eg122$scale
sqrt(varscale)

# for table 12.2
lambda=exp(-eg122$coef[1]/eg122$scale)
varlam=exp(-2*eg122$coef[1]/eg122$scale)*
	(eg122$var[1,1]/eg122$scale^2+eg122$coef[1]^2*varscale/eg122$scale^4-
		2*eg122$coef[1]*covscale/eg122$scale^3)
alpha=1/eg122$scale
varalp=varscale/eg122$scale^4
beta=-eg122$coef[2:length(eg122$coef)]/eg122$scale
covscale=eg122$var[2:5,6]*eg122$scale
varbeta=diag(eg122$var)[2:5]/eg122$scale^2+eg122$coef[2:5]^2*varscale/eg122$scale^4-
	2*eg122$coef[2:5]*covscale/eg122$scale^3
sqrt(varbeta)
temp=rbind(lambda=c(lambda,sqrt(varlam)),alpha=c(alpha,sqrt(varalp)),cbind(beta,sqrt(varbeta)))
colnames(temp)=c('parameter estimate','standard error')
print(temp,digits=2)


#### Estimation and Inference for log-logistic Regression Model ###

### Example 12.1 (continued) on page 402-403 for allo group only
data(alloauto)
# fit a log-logistic model for allo group
eg121=survreg(Surv(time,delta)~1,data=alloauto[alloauto$type==1,],dist='loglogistic')
summary(eg121)
# get variance-covariance estimation
eg121$var
# Note that the default covariance matrix in R is for log(scale) but not scale parameter.
varscale=eg121$var[2,2]*eg121$scale^2
covscale=eg121$var[1,2]*eg121$scale
temp=matrix(c(eg121$var[1,1],covscale,covscale,varscale),ncol=2,nrow=2)
temp


# For transformed parameters
lambda=exp(-eg121$coef/eg121$scale)
alpha=1/eg121$scale
# Based on equation (12.2.7) and (12.2.8) to get the variance of the transformed parameters
varlam=exp(-2*eg121$coef/eg121$scale)*
	(eg121$var[1,1]/eg121$scale^2+eg121$coef^2*varscale/eg121$scale^4-
		2*eg121$coef*covscale/eg121$scale^3)
varalp=varscale/eg121$scale^4
covlamalp=exp(-eg121$coef/eg121$scale)*
	  (covscale/eg121$scale^3-eg121$coef*varscale/eg121$scale^4)
temp=matrix(c(varlam,covlamalp,covlamalp,varalp),ncol=2,nrow=2)
print(temp,digits=2)

### Example 12. 2, Table 12.3 and Table 12.4 on page 404- 405.
data(larynx)
larynx$Z1 = 1*(larynx$stage==2)
larynx$Z2 = 1*(larynx$stage==3)
larynx$Z3 = 1*(larynx$stage==4)
larynx$Z4 = larynx$age

eg122=survreg(Surv(time,delta) ~ Z1+Z2+Z3+Z4,dist="loglogistic",data=larynx)
summary(eg122)
varscale=eg122$var[6,6]*eg122$scale^2
covscale=eg122$var[1,6]*eg122$scale
sqrt(varscale)

# for table 12.4
lambda=exp(-eg122$coef[1]/eg122$scale)
varlam=exp(-2*eg122$coef[1]/eg122$scale)*
	(eg122$var[1,1]/eg122$scale^2+eg122$coef[1]^2*varscale/eg122$scale^4-
		2*eg122$coef[1]*covscale/eg122$scale^3)
alpha=1/eg122$scale
varalp=varscale/eg122$scale^4
beta=-eg122$coef[2:length(eg122$coef)]/eg122$scale
covscale=eg122$var[2:5,6]*eg122$scale
varbeta=diag(eg122$var)[2:5]/eg122$scale^2+eg122$coef[2:5]^2*varscale/eg122$scale^4-
	2*eg122$coef[2:5]*covscale/eg122$scale^3
sqrt(varbeta)
temp=rbind(lambda=c(lambda,sqrt(varlam)),alpha=c(alpha,sqrt(varalp)),cbind(beta,sqrt(varbeta)))
colnames(temp)=c('parameter estimate','standard error')
print(temp,digits=2)

##### Model comparison ####

### Example 12.1 (continued), Table 12. 5 on page 407.
data(alloauto)
logLik=matrix(0,ncol=2,nrow=4)
AIC=logLik
model=c('exponential','weibull','loglogistic','lognormal')
for (i in c(1,2)){
	for (j in c(1:4)){
		eg121=survreg(Surv(time,delta)~1,data=alloauto[alloauto$type==i,],dist=model[j])
		logLik[j,i]=eg121$loglik[1]		
        }
	AIC[,i]=-2*logLik[,i]+2*(c(1,2,2,2)+1)
}
rownames(AIC)=model
rownames(logLik)=model
logLik
AIC
## Note that the log likelihood values from R and SAS are different by a constant in each group. 
## This will lead to different numbers in the table, but the comparison of AIC won't be affected.

## The function 'survreg' does not include generalized gamma distribution.


## When the models are nested, you may use "anova" function in R to test whether the more complicated model is 
## significantly better than the simple model.
## For example, compare the exponentail model with the Weibull model for the allo group
eg121.w=survreg(Surv(time,delta)~1,data=alloauto[alloauto$type==1,],dist='weibull')
eg121.e=update(eg121.w,dist='exponential')
anova(eg121.w,eg121.e)
# For this dataset, the weibull distribution fits significantly better than exponential model with p-value<0.01. 
# This result is also confirmed by testing the log(scale) parameter=0 in Weibull model.



###### Diagnostic Methods for Parametric Models ###### 	

### Example 12.1, Figure 12.1-12.5 on page 410-414 ###
eg121=survfit(coxph(Surv(time,delta)~strata(type),data=alloauto),type='aalen')

# figure 12.1
plot(eg121$time,-log(eg121$surv),type='n',
	xlim=c(0,25),ylim=c(0,1),xlab='Time',ylab='Estimated Cumulative Hazard Rates',
	main='Exponential Model Check')
level=unique(summary(eg121)$strata)
for (i in c(1,2)){ 
	k=(summary(eg121)$strata==level[i])
	lines(summary(eg121)$time[k],-log(summary(eg121)$surv[k]),col=i,lty=i)
}
legend(0,1,c('allo','auto'),col=1:2,lty=1:2)

# figure 12.2
plot(log(eg121$time),log(-log(eg121$surv)),type='n',
	xlim=c(-1,4),ylim=c(-4,0),xlab='Log of Time',ylab='Log Estimated Cumulative Hazard Rates',
	main='Weibull Model Check')
level=unique(summary(eg121)$strata)
for (i in c(1,2)){ 
	k=(summary(eg121)$strata==level[i])
	lines(log(summary(eg121)$time[k]),log(-log(summary(eg121)$surv[k])),col=i,lty=i)
}
legend(-1,0,c('allo','auto'),col=1:2,lty=1:2)



# figure 12.3
plot(log(eg121$time),-log(eg121$surv/(1-eg121$surv)),type='n',
	xlim=c(-1,4),ylim=c(-4,1),xlab='Log of Time',ylab='Log of Odds',
	main='Log-Logistic Model Check')
level=unique(summary(eg121)$strata)
for (i in c(1,2)){ 
	k=(summary(eg121)$strata==level[i])
	lines(log(summary(eg121)$time[k]),-log(summary(eg121)$surv[k]/(1-summary(eg121)$surv[k])),col=i,lty=i)
}
legend(-1,1,c('allo','auto'),col=1:2,lty=1:2)


# figure 12.4
plot(log(eg121$time),qnorm(1-eg121$surv),type='n',
	xlim=c(-1,4),ylim=c(-2,0.5),xlab='Log Time',ylab='Normal Quantile',
	main='Log-Normal Model Check')
level=unique(summary(eg121)$strata)
for (i in c(1,2)){ 
	k=(summary(eg121)$strata==level[i])
	lines(log(summary(eg121)$time[k]),qnorm(1-summary(eg121)$surv[k]),col=i,lty=i)
}
legend(-1,0.5,c('allo','auto'),col=1:2,lty=1:2)


# figure 12.5
p=seq(from=0,to=1,by=0.05)
# KM estimate for survival
eg121=survfit(Surv(time,delta)~strata(type),data=alloauto)
tp=NULL
for (i in c(1,2)){ 
	k=(summary(eg121)$strata==level[i])
	time=summary(eg121)$time[k]
	surv=summary(eg121)$surv[k]
	t=NULL
	for (j in p) t=c(t,min(time[surv<=1-j]))
	tp=cbind(tp,t)
}
plot(tp[,2],tp[,1],type='b',xlim=c(0,15),main='QQ Plot for Checking AFT Model')
