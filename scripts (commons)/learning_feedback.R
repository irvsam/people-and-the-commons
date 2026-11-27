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


# People's harvest depends on how full the lake is
harvest_rule <- function(R) {
  conservation <- plogis(10 * (0.5 - R))   # smooth dial from 0 to 1. When R is low it is near 1 (everyone conserves). When R is high it is near 0 (nobody does).
  conservation * 0.05 + (1 - conservation) * 0.32 # mixes the two harvests (gentle 0.05, greedy 0.32) according to dial above
}

run_feedback <- function(R0, periods = 60) {
  R <- numeric(periods + 1); R[1] <- R0
  for (t in seq_len(periods)) R[t + 1] <- step(R[t], harvest_rule(R[t]))
  tibble(time = 0:periods, R = R, R0 = R0)
}

map_dfr(c(0.05, 0.15, 0.25, 0.30, 0.32), run) |>
  ggplot(aes(time, R, colour = factor(H))) + geom_line()

map_dfr(c(0.05, 0.2, 0.5, 0.8, 0.95), run_feedback) |>
  ggplot(aes(time, R, colour = factor(R0))) + geom_line()


# Here we add a delay in years to the model. the people act according to an old view of the lake not how it looks right now
run_delay <- function(delay, R0 = 0.8, periods = 100) {
  R <- numeric(periods + 1); R[1] <- R0
  for (t in seq_len(periods)) {
    seen <- R[max(1, t - delay)]              # the lake level people are looking at
    R[t + 1] <- step(R[t], harvest_rule(seen))
  }
  tibble(time = 0:periods, R = R, delay = delay)
}

map_dfr(c(0,1,  3, 8, 12, 20), run_delay) |>
  ggplot(aes(time, R, colour = factor(delay))) + geom_line()
