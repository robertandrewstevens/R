# Statistical Models in S, edited by Chambers & Hastie, 1992
# also see "R: Notes on Statistical Models in S" at
# http://sphaerula.com/legacy/R/SMiS.html

# check for available datasets
library(help = "datasets")
library(MASS)
library(rpart)
data()
data(package = .packages(all.available = TRUE))

# Chapter 1:  An Appetizer

# 1.1 A Manufacturing Experiment

solder.balance <- read.csv("SolderBalance.csv", header = TRUE)

sample.runs <- sample(seq(720), 10)
solder.balance[sample.runs, ]

solder.balance <- within(solder.balance, {
     Opening <- as.factor(Opening)
     Solder  <- as.factor(Solder)
     Mask    <- as.factor(Mask)
     PadType <- as.factor(PadType)
     Panel   <- as.factor(Panel)
})

summary(solder.balance)

plot.design(solder.balance)

par(mfrow = c(1, 2))
plot(Skips ~ Opening + Mask, data = solder.balance)

# 1.2 Models for the Experimetal Results

fit1 <- aov(sqrt(Skips) ~ ., data = solder.balance)
fit1

plot(fitted(fit1), sqrt(solder.balance$Skips), pty = "s", 
     xlim = c(-2, 8), ylim = c(-2, 8))
abline(0, 1, lty = 3)

fit2 <- aov(sqrt(Skips) ~ .^2, data = solder.balance)
summary(fit2)

plot(fitted(fit2), sqrt(solder.balance$Skips), pty = "s", 
     xlim = c(-2, 8), ylim = c(-2, 8))
abline(0, 1, lty = 3)

fit3 <- aov(sqrt(Skips) ~ . + (Opening + Solder + Mask)^2, data = solder.balance)
fit3

plot(fitted(fit3), sqrt(solder.balance$Skips), pty = "s", 
     xlim = c(-2, 8), ylim = c(-2, 8))
abline(0, 1, lty = 3)

# 1.3 A Second Experiment

solder2 <- read.csv("solder2.csv", header = TRUE)

solder2 <- within(solder2, {
  Opening <- as.factor(Opening)
  Solder  <- as.factor(Solder)
  Mask    <- as.factor(Mask)
  PadType <- as.factor(PadType)
  Panel   <- as.factor(Panel)
})

fit3.2 <- update(fit3, data = solder2, na.action = na.omit)

plot(fitted(fit3.2), sqrt(solder2$Skips), pty = "s", 
     xlim = c(-2, 8), ylim = c(-2, 8))
abline(0, 1, lty = 3)

par(mfrow = c(1, 1))
plot.design(solder2)

fit3.binary <- glm(Skips > 0 ~ . + (Opening + Solder + Mask)^2, 
                   data = solder2, family = binomial)

exp1.pois <- glm(Skips ~ . + (Opening + Solder + Mask)^2, 
                   data = solder.balance, family = poisson)

par(mfrow = c(1, 2))

plot(sqrt(fitted(exp1.pois)), sqrt(solder.balance$Skips), pty = "s", 
     xlim = c(0, 8), ylim = c(0, 8))
abline(0, 1, lty = 3)

exp2.pois <- update(exp1.pois, data = solder2)

plot(sqrt(fitted(exp2.pois)), sqrt(solder2$Skips), pty = "s", 
     xlim = c(0, 8), ylim = c(0, 8))
abline(0, 1, lty = 3)

par(mfrow = c(1, 1))

# Chapter 2:  Statistical Models

# 2.3.2 Coding Factors by Contrasts

contr.poly(4)
contr.helmert(4)
contr.sum(4)
contr.treatment(4)
qr(cbind(1, contr.treatment(4)))$rank

options()$contrasts
options(contrasts = c("contr.treatment", "contr.poly"))

# 2.4.2 Formulas and Terms

form1 <- Skips ~ Panel * Opening
terms1 <- terms(form1)
as.vector(terms1)
names(attributes(terms1))
attr(terms1, "formula") # NULL
attr(terms1, "factors")
attr(terms1, "order") 
attr(terms1, "variables")
attr(terms1, "term.labels")

# 2.4.3 Terms and the Model Matrix

attach(market.frame) # doesn't seem to be available in R anywhere
                     # either get from S-PLUS CDs or use a similar dataset

model1 <- model.matrix(~ usage + nonpub*education)
print(model1[1:5, ], abbreviate = T)
dim(model1)

dimnames(model1[[2]])
names(attributes(model1))
attr(model1, "assign")

# Try http://sphaerula.com/legacy/R/SMiS.html
require(package = datasets)
ff <- log(Volume) ~ log(Height) + log(Girth)
mm <- model.matrix(object = ff, data = trees)
mm

# Chapter 3:  Data for Models

library(data)

# 3.1.1 Example:  Automobile Data

summary10 <- sample(row.names(cu.summary), 10)
summary10 <- sort(summary10)
cu.summary[summary10, ]

# 3.1.2 Example:  A Manufacturing Experiment

sampleruns <- sample(row.names(solder), 10)
solder[sampleruns, ]

# 3.1.3 Example:  A Marketing Study

attach(market.frame) # doesn't seem to be available in R anywhere
                     # either get from S-PLUS CDs or use a similar dataset
plot(age)
plot(nonpub, usage)

# 3.2.1 Variables in Data Frames; Factors

sex <- c("Male", "Male", "Male", "Female", "Female", "Male", "Female", "Male", "Male",
         "Male")
sex <- as.factor(sex)
sex

sex == "Male"
sex + 1 # + not meaningful for factors

codes(sex) # NA in R - use "unclass"
unclass(sex)
levels(sex)

osex <- ordered(sex, c("Male", "Female"))
osex

osex <- sex
ordered(osex) <- c("Male", "Female") # Doesn't work in R?


# Chapter 4:  Linear Models

# Chapter 5:  Analysis of Variance; Designed Experiments

# Chapter 6:  Generalized Linear Models

# Chapter 7:  Generalized Additive Models

# Chapter 8:  Local Regression Models

# Chapter 9:  Tree-Based Models

# Chapter 10:  Nonlinear Models

# Appendex A:  Classes and Methods:  Object-oriented Programming in S


