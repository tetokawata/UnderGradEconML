# 異質性を推定する

set.seed(111)

library(tidyverse)

df <- read_csv("example.csv")

Y <- df$price

X <- model.matrix(
  ~ reform + size + tenure + reform:tenure, 
  df) # reformの差 + その差がtenureによってどう異なるか?

X <- X[,-1]

model <- hdm::rlassoEffects(
  x = X,
  y = Y,
  index = c(1,4),
  method = "partialling out"
)

confint(model)

hdm::rlassoEffects(
  x = X,
  y = Y,
  index = grep("reform",colnames(X)),
  method = "partialling out"
)

# ctr + S
# ctr + A -> ctr + Enter