# Welcome to the Togaware Data Science Model Template.
#
# Australian Weather Dataset.
# Decision Tree Classification.
#
# File: 62_rpart.R
#
# This template provides a starting point for the 
# data scientist build analytic models. By no means
# is it the end point of the data science journey.
#
# This R script is automatically extracted from a knitr
# file with a .Rnw extension. That file includes a broader 
# narrative and explanation of the journey through our data.
# Before our own journey into literate programming we can
# make use of these R scripts as our templates for data science.
# 
# The template is under regular revision and improvement
# and is provided as is. It is published as an appendix to the 
# book, Quick Start Data Science in R from CRC Press (pending).
#
# Copyright (c) 2014-2016 Togaware.com
# Authored by and feedback to Graham.Williams@togaware.com
# License: Creative Commons Attribution-ShareAlike CC BY-SA 
#
# Version: 20161016T072816

#### DECISION TREE ------------------------------------

library(rpart)        # Model: decision tree.

## Build Model on Training Dataset ------------------

# Splitting function: "anova" "poisson" "class" "exp"

mthd <- "class"

# Splitting function parameters.

prms <- list(split="information"   # "information" "gini" 
         # , prior=c(0.5, 0.5)     # Sum to 1.
         # , loss=matrix(c(0,10,1,0), byrow=TRUE, nrow=2)
             )

# Control the training.

ctrl <- rpart.control(maxdepth=3	# 30
                  # , minsplit=20	# 20
                  # , minbucket=7	# minsplit/3
                  # , cp=0.01		# Complexity 0.01
                  # , maxcompete=4	# 4
                  # , maxsurrogate=5    # 5
                  # , usesurrogate=2	# 2
                  # , xval=10		# 10
                  # , surrogatestyle=0	# 0
                      )

m.rp <- rpart(form, ds[train, vars], method=mthd, parms=prms, control=ctrl)

model  <- m.rp
m.type <- "rpart"
m.desc <- "Decision Tree"

# Basic model summary.

model

summary(model)

# Visually expose the discovered knowledge.

ggVarImp(model)

fancyRpartPlot(model)

## Evaluate Model on Validation Dataset ------------------

model %>%
  predict(newdata=ds[validate, vars], type="class") %T>%
  {head(., 20) %>% print()} ->
va.class

model %>% # Assumes 2 class
  predict(newdata=ds[validate, vars])[,2] %T>%
  {head(., 20) %>% print()} ->
va.prob

# Basic confusion matrix.

table(va.target, va.class, useNA="ifany", dnn=c("Actual", "Predicted"))

# Compute basic performance information on validation dataset.

per  <- errorMatrix(va.target, va.class)
pred <- prediction(va.prob, va.target)

# Basic performance.

sprintf("Overall accuracy percentage = %s%%\n",
        100*round(sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Overall error percentage = %s%%\n",
        100*round(1-sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Averaged class error percentage = %s%%\n",
        100*round(mean(per[,"Error"], na.rm=TRUE), 2)) %>% cat()

sprintf("Area under the curve = %s%%\n",
        100*round(attr(performance(pred, "auc"), "y.values")[[1]], 2)) %>% cat()

# Display the error matrix.

round(100*per, 0)

# Visual evaluation.

riskchart(va.prob,
          va.target,
          va.risk, 
          title="Risk Chart " %s+% m.desc %s+% " Test Dataset",
          risk.name=risk, recall.name=target,
          show.lift=TRUE, show.precision=TRUE, legend.horiz=FALSE)

rocChart(va.prob, va.target)

## Tune Model on Training Dataset ------------------

# Splitting function: "anova" "poisson" "class" "exp"

mthd <- "class"

# Splitting function parameters.

prms <- list(split="information"   # "information" "gini" 
         # , prior=c(0.5, 0.5)     # Sum to 1.
         # , loss=matrix(c(0,10,1,0), byrow=TRUE, nrow=2)
             )

# Control the training.

ctrl <- rpart.control(maxdepth=30	# 30
                    , minsplit=9	# 20
                  # , minbucket=7	# minsplit/3
                    , cp=0.001		# Complexity 0.01
                  # , maxcompete=4	# 4
                  # , maxsurrogate=5    # 5
                  # , usesurrogate=2	# 2
                  # , xval=10		# 10
                  # , surrogatestyle=0	# 0
                      )

m.rp <- rpart(form, ds[train, vars], method=mthd, parms=prms, control=ctrl)

model  <- m.rp
m.type <- "rpart"
m.desc <- "Decision Tree"

# Basic model summary.

model

summary(model)

# Visually expose the discovered knowledge.

ggVarImp(model)

fancyRpartPlot(model)

## Evaluate Model on Validation Dataset ------------------

model %>%
  predict(newdata=ds[validate, vars], type="class") %T>%
  {head(., 20) %>% print()} ->
va.class

model %>%  # Assumes 2 class
  predict(newdata=ds[validate, vars])[,2] %T>%
  {head(., 20) %>% print()} ->
va.prob

# Basic confusion matrix.

table(va.target, va.class, useNA="ifany", dnn=c("Actual", "Predicted"))

# Compute basic performance information on validation dataset.

per <- errorMatrix(va.target, va.class)

# Basic performance.

sprintf("Overall accuracy percentage = %s%%\n",
        100*round(sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Overall error percentage = %s%%\n",
        100*round(1-sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Averaged class error percentage = %s%%\n",
        100*round(mean(per[,"Error"], na.rm=TRUE), 2)) %>% cat()

sprintf("Area under the curve = %s%%\n",
        100*round(attr(performance(pred, "auc"), "y.values")[[1]], 2)) %>% cat()

# Display the error matrix.

round(100*per, 0)

# Visual evaluation.

riskchart(va.prob,
          va.target,
          va.risk, 
          title="Risk Chart " %s+% m.desc %s+% " Validation Dataset",
          risk.name=risk, recall.name=target,
          show.lift=TRUE, show.precision=TRUE, legend.horiz=FALSE)

rocChart(va.prob, va.target)

## Final Evaluation on Test Dataset ------------------

model %>%
  predict(newdata=ds[test, vars], type="class") %T>%
  {head(., 20) %>% print()} ->
te.class

model %>%  # Assumes 2 class
  predict(newdata=ds[test, vars])[,2] %T>%
  {head(., 20) %>% print()} ->
te.prob

# Basic confusion matrix.

table(te.target, te.class, useNA="ifany", dnn=c("Actual", "Predicted"))

# Compute basic performance information on test dataset.

per  <- errorMatrix(te.target, te.class)
pred <- prediction(va.prob, va.target)

# Basic performance.

sprintf("Overall accuracy percentage = %s%%\n",
        100*round(sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Overall error percentage = %s%%\n",
        100*round(1-sum(diag(per), na.rm=TRUE), 2)) %>% cat()

sprintf("Averaged class error percentage = %s%%\n",
        100*round(mean(per[,"Error"], na.rm=TRUE), 2)) %>% cat()

sprintf("Area under the curve = %s%%\n",
        100*round(attr(performance(pred, "auc"), "y.values")[[1]], 2)) %>% cat()

# Display the error matrix.

round(100*per, 0)

# Visual evaluation.

riskchart(te.prob,
          te.target,
          te.risk, 
          title="Risk Chart " %s+% m.desc %s+% " Test Dataset",
          risk.name=risk, recall.name=target,
          show.lift=TRUE, show.precision=TRUE, legend.horiz=FALSE)

rocChart(te.prob, te.target)

