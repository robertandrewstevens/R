# An Introduction to Recursive Partitioning Using the RPART Routines
# by Terry M. Therneau and Elizabeth J. Atkinson, Mayo Foundation
# January 25, 2014 (longintro.pdf)

library(rpart)

# 3.3 Example: Stage C prostate cancer (class method)

progstat <- factor(stagec$pgstat, levels = 0:1, labels = c("No", "Prog"))
cfit <- rpart(progstat ~ age + eet + g2 + grade + gleason + ploidy,
                data = stagec, method = 'class')
print(cfit)
par(mar = rep(0.1, 4))
plot(cfit)
text(cfit)
# Figure 3: Classification tree for the Stage C data

# 3.4 Variable importance

temp <- with(stagec, table(cut(grade, c(0, 2.5, 4)),
                           cut(gleason, c(2, 5.5, 10)),
                           exclude = NULL))
temp

# 4.3 Example: The Stochastic Digit Recognition Problem

set.seed(1953) # An auspicious year
n <- 200
y <- rep(0:9, length = 200)
temp <- c(1,1,1,0,1,1,1,
          0,0,1,0,0,1,0,
          1,0,1,1,1,0,1,
          1,0,1,1,0,1,1,
          0,1,1,1,0,1,0,
          1,1,0,1,0,1,1,
          0,1,0,1,1,1,1,
          1,0,1,0,0,1,0,
          1,1,1,1,1,1,1,
          1,1,1,1,0,1,0)
lights <- matrix(temp, 10, 7, byrow = TRUE) # The true light pattern 0-9
temp1 <- matrix(rbinom(n*7, 1, 0.9), n, 7) # Noisy lights
temp1 <- ifelse(lights[y + 1, ] == 1, temp1, 1 - temp1)
temp2 <- matrix(rbinom(n*17, 1, 0.5), n, 17) # Random lights
x <- cbind(temp1, temp2)

dfit <- rpart(y ~ x, method='class',
                control = rpart.control(xval = 10, minbucket = 2, cp = 0))
printcp(dfit)

fit9 <- prune(dfit, cp = 0.02)
par(mar = rep(0.1, 4))
plot(fit9, branch = 0.3, compress = TRUE)
text(fit9)
# Figure 4: Optimally pruned tree for the stochastic digit recognition data

# 5.3 Example: Stage C prostate cancer (cont.)

printcp(cfit)
summary(cfit, cp = 0.06)

# 6.2 Example: Consumer Report Auto Data

fit1 <- rpart(Reliability ~ Price + Country + Mileage + Type,
              data = cu.summary, parms = list(split = 'gini'))
fit2 <- rpart(Reliability ~ Price + Country + Mileage + Type,
              data = cu.summary, parms = list(split = 'information'))
par(mfrow = c(1,2), mar = rep(0.1, 4))
plot(fit1, margin = 0.05); text(fit1, use.n = TRUE, cex = 0.8)
plot(fit2, margin = 0.05); text(fit2, use.n = TRUE, cex = 0.8)
# Figure 5: Displays the rpart-based model relating automobile Reliability to car type,
# price, and country of origin. The figure on the left uses the gini splitting index
# and the figure on the right uses the information splitting index.

summary(fit1, cp = 0.06)

fit3 <- rpart(Reliability ~ Price + Country + Mileage + Type,
              data=cu.summary, parms=list(split='information'),
              maxdepth=2)
summary(fit3)

with(cu.summary, table(Reliability, Type))

# 6.3 Example: Kyphosis data

lmat <- matrix(c(0, 3, 4, 0), nrow = 2, ncol = 2, byrow = FALSE)
fit1 <- rpart(Kyphosis ~ Age + Number + Start, data = kyphosis)
fit2 <- rpart(Kyphosis ~ Age + Number + Start, data = kyphosis,
              parms = list(prior = c(0.65, 0.35)))
fit3 <- rpart(Kyphosis ~ Age + Number + Start, data = kyphosis,
              parms = list(loss = lmat))

par(mfrow = c(1, 3), mar = rep(0.1, 4))
plot(fit1); text(fit1, use.n = TRUE, all = TRUE, cex = 0.8)
plot(fit2); text(fit2, use.n = TRUE, all = TRUE, cex = 0.8)
plot(fit3); text(fit3, use.n = TRUE, all = TRUE, cex = 0.8)
# Figure 6: Displays the rpart-based models for the presence/absence of kyphosis.
# The figure on the left uses the default prior (0.79,0.21) and loss; 
# the middle figure uses the userdefined prior (0.65,0.35) and default loss;
# and the third figure uses the default prior and the user-defined loss 
# L(1, 2) = 3; L(2, 1) = 2).

summary(fit1)
summary(fit2)
summary(fit3)

# 7.2 Example: Consumer Report car data

cars <- car90[, -match(c("Rim", "Tires", "Model2"), names(car90))]
carfit <- rpart(Price/1000 ~ ., data = cars)
carfit

printcp(carfit)

summary(carfit, cp = 0.1)

par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)
rsq.rpart(carfit)
# Figure 7: Both plots were obtained using the function rsq.rpart(carfit).
# The figure on the left shows that the first split offers the most information. 
# The figure on the right suggests that the tree should be pruned to include only
# 1 or 2 splits.

par(mfrow = c(1, 1))
plot(predict(carfit), jitter(resid(carfit)))
temp <- carfit$frame[carfit$frame$var == '<leaf>', ]
axis(3, at = temp$yval, as.character(row.names(temp)))
mtext('leaf number', side = 3, line = 3)
abline(h = 0, lty = 2)
# Figure 8: This plot shows the (observed-expected) cost of cars versus the predicted
# cost of cars based on the nodes/leaves in which the cars landed. 
# There appears to be more variability in node 7 than in some of the other leaves.

# 7.3 Example: Stage C data (anova method)

cfit2 <- rpart(pgstat ~ age + eet + g2 + grade + gleason + ploidy, data = stagec)
printcp(cfit2)
print(cfit2, cp = 0.03)

# 8.3 Example: solder data

sfit <- rpart(skips ~ Opening + Solder + Mask + PadType + Panel, data = solder, method = 'poisson',
              control = rpart.control(cp = 0.05, maxcompete = 2))
sfit
summary(sfit, cp = 0.1)

par(mar = rep(0.1, 4))
plot(sfit)
text(sfit, use.n = TRUE, min = 3)
fit.prune <- prune(sfit, cp = 0.10)
plot(fit.prune)
text(fit.prune, use.n = TRUE, min = 2)
# Figure 9: The first figure shows the solder data, fit with the poisson method, using a cp value of 0.05. 
# The second figure shows the same fit, but with a cp value of 0.10.
# The function prune.rpart was used to produce the smaller tree.

# 8.4 Example: Stage C Prostate cancer, survival method

require(survival)
temp <- coxph(Surv(pgtime, pgstat) ~ 1, stagec)
newtime <- predict(temp, type = 'expected')

pfit <- rpart(Surv(pgtime, pgstat) ~ age + eet + g2 + grade + gleason + ploidy, data = stagec)
print(pfit)
pfit2 <- prune(pfit, cp = 0.016)

par(mar = rep(0.2, 4))
plot(pfit2, uniform = TRUE, branch = 0.4, compress = TRUE)
text(pfit2, use.n = TRUE)
# Figure 10: Survival fit to the stage C prostate data.

temp <- snip.rpart(pfit2, 6)
km <- survfit(Surv(pgtime, pgstat) ~ temp$where, stagec)
par(mar = c(5, 4, 4, 2) + 0.1)
plot(km, lty = 1:4, mark.time = FALSE, xlab = "Years", ylab = "Progression")
legend(10, 0.3, paste('node', c(4, 5, 6, 7)), lty = 1:4)
# Figure 11: Survival plot based on snipped rpart object. 
# The probability of tumor progression is greatest in node 8, 
# which has patients who are older and have a higher initial tumor grade.

# 9 Plotting options

fit <- rpart(pgstat ~ age + eet + g2 + grade + gleason + ploidy, stagec, control = rpart.control(cp = 0.025))
par(mar = rep(0.2, 4))
plot(fit)
text(fit)
# Figure 12: plot(fit); text(fit)

par(mar = rep(0.2, 4))
plot(fit, uniform = TRUE)
text(fit, use.n = TRUE, all = TRUE)
# Figure 13: plot(fit, uniform = TRUE); text(fit, use.n = TRUE, all = TRUE)

par(mar = rep(0.2, 4))
plot(fit, branch = 0)
text(fit, use.n = TRUE)
# Figure 14: plot(fit, branch=0); text(fit, use.n = TRUE)

par(mar = rep(0.2, 4))
plot(fit, branch = 0.4,uniform = TRUE, compress = TRUE)
text(fit, all = TRUE, use.n = TRUE)
# Figure 15: plot(fit, branch = 0.4, uniform = TRUE, compress = TRUE)

par(mar = rep(0.2, 4))
plot(fit, uniform = TRUE, branch = 0.2, compress = TRUE, margin = 0.1)
text(fit, all = TRUE, use.n = TRUE, fancy = TRUE, cex= 0.9)
# Figure 16: Fancier plot

# 10 Other functions

carfit <- rpart(Price/1000 ~ ., cars)
carfit$cptable
price2 <- cars$Price[!is.na(cars$Price)]/1000
temp <- xpred.rpart(carfit)
errmat <- price2 - temp
abserr <- colMeans(abs(errmat))
rbind(abserr, relative = abserr/mean(abs(price2 - mean(price2))))

