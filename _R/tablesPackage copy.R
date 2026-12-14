# The tables Package
# Duncan Murdoch
# November 12, 2013

library(tables)
library(booktabs) # package 'booktabs' is not available (for R version 3.0.2)

# 1 Introduction

dim(iris)
str(iris)

tabular((Species + 1) ~ (n = 1) + Format(digits = 2)*
  (Sepal.Length + Sepal.Width)*(mean + sd), data = iris)

booktabs()

# 2 Reference

set.seed(100)
X <- rnorm(10)
X
A <- sample(letters[1:2], 10, rep = TRUE)
A
F <- factor(A)
F

# 2.1 Function syntax

# 2.1.4 table_options(), booktabs()

latex(
  tabular((Species + 1) ~ (n = 1) + Format(digits = 2)*
    (Sepal.Length + Sepal.Width)*(mean + sd), data = iris)
)
