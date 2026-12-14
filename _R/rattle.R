# Package 'rattle', January 22, 2013
# Title Graphical user interface for data mining in R
# Version 2.6.25, Date 2013-01-22

library(rattle)
rattle()

# calculate:  AUC Determine area under a curve (e.g. a risk or recall curve) of a risk
# chart
# Examples

# this is usually used in the context of the evaluateRisk function
# Not run: ev <- evaluateRisk(predicted, actual, risk)

# imitate this output here
ev <- data.frame(Caseload=c(1.0, 0.8, 0.6, 0.4, 0.2, 0),
                 Precision=c(0.15, 0.18, 0.21, 0.25, 0.28, 0.30),
                 Recall=c(1.0, 0.95, 0.80, 0.75, 0.5, 0.0),
                 Risk=c(1.0, 0.98, 0.90, 0.77, 0.30, 0.0))

# Calculate the areas unde the Risk and the Recall curves.
calculateAUC(ev$Caseload, ev$Risk)
calculateAUC(ev$Caseload, ev$Recall)


# evaluateRisk:  Summarise the performance of a data mining model
# Examples

# simulate the data that is typical in data mining

# we often have only a small number of positive known case
cases <- 1000
actual <- as.integer(rnorm(cases) > 1)
adjusted <- sum(actual)
nfa <- cases - adjusted

# risks might be dollar values associated adjusted cases
risks <- rep(0, cases)
risks[actual==1] <- round(abs(rnorm(adjusted, 10000, 5000)), 2)

# our models will generated a probability of a case being a 1
predicted <- rep(0.1, cases)
predicted[actual==1] <- predicted[actual==1] + rnorm(adjusted, 0.3, 0.1)
predicted[actual==0] <- predicted[actual==0] + rnorm(nfa, 0.1, 0.08)
predicted <- signif(predicted)

# call upon evaluateRisk to generate performance summary
ev <- evaluateRisk(predicted, actual, risks)

# have a look at the first few and last few
head(ev)
tail(ev)

# the performance is usually presented as a Risk Chart
# under the CRAN MS/Windows this causes a problem, so don't run for now
# Not run: plotRisk(ev$Caseload, ev$Precision, ev$Recall, ev$Risk)


# genPlotTitleCmd:  Generate a string to add a title to a plot
# Examples

# generate some random plot
plot(rnorm(100))

# generate the string representing the command to add titles
tl <- genPlotTitleCmd("Sample Plot of", "No Particular Importance")

# cause the string to be executed as an R command
eval(parse(text=tl))


# plotBenfordsLaw:  Plot a chart comparing Benford's Law with a supplied numeric vertor
# Examples

# A simple example using the audit data from Rattle.
data(audit)
plotBenfordsLaw(audit$Income)


# plotNetwork:  Plot a circular map of network links between entities
# Examples

# Create a small sample matrix.
flow <- matrix(c(0, 10000, 0, 0, 20000,
                 1000, 0, 10000, 0, 0,
                 5000, 0, 0, 0, 3000,
                 0, 1000000, 600000, 0, 0,
                 0, 50000, 0, 500000, 0),
               nrow=5, byrow=TRUE)
rownames(flow) <- colnames(flow) <- c("A", "B", "C", "D", "E")
plotNetwork(flow)

# Use data from the network package.
data(flo)
plotNetwork(flo)


# plotOptimalLine:  Plot three lines on a risk chart, one vertical and two horizontal
# Examples

# this is usually used in the context of the plotRisk function
# Not run: ev <- evaluateRisk(predicted, actual, risk)
# imitate this output here

ev <- NULL
ev$Caseload <- c(1.0, 0.8, 0.6, 0.4, 0.2, 0)
ev$Precision <- c(0.15, 0.18, 0.21, 0.25, 0.28, 0.30)
ev$Recall <- c(1.0, 0.95, 0.80, 0.75, 0.5, 0.0)
ev$Risk <- c(1.0, 0.98, 0.90, 0.77, 0.30, 0.0)

# plot the Risk Chart
plotRisk(ev$Caseload, ev$Precision, ev$Recall, ev$Risk,
         chosen=60, chosen.label="Pr=0.45")

# plot the optimal point
plotOptimalLine(40, 77, 75, colour="maroon")


# plotRisk:  Plot a risk chart
# Examples

# this is usually used in the context of the evaluateRisk function
# Not run: ev <- evaluateRisk(predicted, actual, risk)

# imitate this output here
ev <- NULL
ev$Caseload <- c(1.0, 0.8, 0.6, 0.4, 0.2, 0)
ev$Precision <- c(0.15, 0.18, 0.21, 0.25, 0.28, 0.30)
ev$Recall <- c(1.0, 0.95, 0.80, 0.75, 0.5, 0.0)
ev$Risk <- c(1.0, 0.98, 0.90, 0.77, 0.30, 0.0)

# plot the Risk Chart
plotRisk(ev$Caseload, ev$Precision, ev$Recall, ev$Risk,
         chosen=60, chosen.label="Pr=0.45")

# Add a title
eval(parse(text=genPlotTitleCmd("Sample Risk Chart")))


# riskchart Plot a risk chart
# Examples

# this is usually used in the context of the evaluateRisk function
# Not run: ev <- evaluateRisk(predicted, actual, risk)

## imitate this output here
ev <- data.frame(Caseload=c(1.0, 0.8, 0.6, 0.4, 0.2, 0),
                 Precision=c(0.15, 0.18, 0.21, 0.25, 0.28, 0.30),
                 Recall=c(1.0, 0.95, 0.80, 0.75, 0.5, 0.0),
                 Risk=c(1.0, 0.98, 0.90, 0.77, 0.30, 0.0))

# plot the Risk Chart
riskchart(ev, chosen=60, chosen.label="Pr=0.45")

# Add a title
eval(parse(text=genPlotTitleCmd("Sample Risk Chart")))
