library(rsurv)
library(survival)
library(tidyverse)

set.seed(12345)
n = 1000

simdata = tibble(
  cov = sample(c("A", "B"), size = n, replace = TRUE)
) |>
  mutate(
    t = rypreg(runif(n), ~ cov, beta = 2, phi = -1.1, 
               dist = "weibull", shape = 1, scale = 1),
    c = rexp(n, rate = 1/3)
  ) |>
  rowwise() |>
  mutate(
    tempo = min(t, c),
    status = as.numeric(tempo == t)
  ) |>
  select(-c(t, c))

simdata |>
  filter(as.logical(status))

survfit(Surv(tempo, status)~cov, data = simdata) |>
  plot(mark.time=T)
