library(dplyr); library(purrr); library(ggplot2)

# we are using a very simple idea: a lake of fish
# R is how full the lake
# regrowth is fastest when the lake is about half full
# people take a fixed amount H

# returns the value for R after each run so how full the lake is after a run
step <- function(R, H, r = 1.2) pmin(pmax(R + r * R * (1 - R) - H, 0), 1)

# starts at 80% full and over 60 years by default
# the function gives us the full story of one lake over the given time period.
run <- function(H, R0 = 0.8, periods = 60) {
  
  # R starts as an empty list of 0s
  # then the first value of the list is set to R0 (default 0,8)
  R <- numeric(periods + 1); R[1] <- R0
  
  # set each value in the list of R's after running the step function for that year
  for (t in seq_len(periods)) R[t + 1] <- step(R[t], H)
  
  # put results into a table
  tibble(time = 0:periods, R = R, H = H)
}

map_dfr(c(0.05, 0.15, 0.25, 0.30, 0.32), run) |>
  ggplot(aes(time, R, colour = factor(H))) + geom_line()