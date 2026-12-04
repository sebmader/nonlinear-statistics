# Exercise 1 - Individual chick growth

library("brms")
library("ggplot2")
library("BayesFR")
library("rTPC")

str(ChickWeight)

ggplot(
  data = ChickWeight,
  aes(x = Time, y = weight, col = Diet)
) +
  geom_jitter(alpha = 0.5, width = 0.1, height = 0) +
  facet_wrap(~Diet)

basic_formula <- bf(
  weight ~ (w_max) / (1 + (w_max / w_0 - 1) * exp(-growth * time))
)

priors <- c(
  prior(normal(1000, 100), nlpar = "w_max", lb = 0),
  prior(normal(40, 10), nlpar = "w_0", lb = 0)
)

basic_model <- brms(
  basic_formula,
  w_max ~ 1,
  w_0 ~ 1,
  growth ~ 1
)
