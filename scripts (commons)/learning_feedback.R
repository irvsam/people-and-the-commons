library(dplyr); library(purrr); library(ggplot2)

# we are using a very simple idea: a lake of fish
# R is how full the lake
# regrowth is fastest when the lake is about half full
# people take a fixed amount H

# returns the value for R after each run so how full the lake is after a run
step <- function(R, H, r = 1.2) pmin(pmax(R + r * R * (1 - R) - H, 0), 1)


run <- function(H, R0 = 0.8, periods = 60) {
  R <- numeric(periods + 1); R[1] <- R0
  for (t in seq_len(periods)) R[t + 1] <- step(R[t], H)
  tibble(time = 0:periods, R = R, H = H)
}

map_dfr(c(0.05, 0.15, 0.25, 0.30, 0.32), run) |>
  ggplot(aes(time, R, colour = factor(H))) + geom_line()