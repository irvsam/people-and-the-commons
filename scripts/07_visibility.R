# The question: does visibility of animal wealth push a community over a grazing tipping point?
# This links directly to my cattle complex question.
#
# Inspired by Clark et al. (2026): individuals imitate others based on an observed payoff
#   P_i = W_i + v * L_i   (v = how much more visible animals are than cash; Clark use 0.10)
# This is a small version of their model - it isolates one dynamic:
# there is one community, with one shared pasture, and payoff-biased imitation of herd-size targets.

# Also Hoag (2018)
# Main question: if animals are more visible than cash, does that push the community to keep more 
# animals and tip the pasture into collapse?

library(tidyverse)
set.seed(42)

# ---- helpers ---------------------------------------------------------------

# to get the gini coefficient

gini <- function(x) {
  x <- sort(x)                      # poorest first, richest last
  n <- length(x)
  total <- sum(x)
  
  if (total <= 0) return(0)         # if nobody has anything
  
  ranks <- seq_len(n)              # 1 = poorest, n = richest
  rank_weighted_sum <- sum(ranks * x)
  
  # Large when the big values sit at the high ranks (wealth concentrated at the top)
  top_heaviness <- 2 * rank_weighted_sum / (n * total)
  
  # What top_heaviness would be if everyone had exactly the same amount
  equal_baseline <- (n + 1) / n
  
  top_heaviness - equal_baseline
}

# ---- one season on the shared pasture ----------------------------------------
# takes grass cover at the start of the season, the herders’ animals and the rain, 
# and returns the grass left at the end plus how well the animals were fed.

# G is a fraction of the ground covered by grass, so it should stay between 0 and 1
graze_season <- function(G, A, rain, bite = 0.0005, r_grass = 0.9, seed_g = 0.03) {
  
  # 1. Grass regrows first
  # using logistic growth because of the nature of fields. A bare pasture barely grows, 
  # a full one barely grows. growth generally peaks in the middle. 
  # Multiplying by rain makes wet years grow more
  
  logistic_growth <- r_grass * rain * G * (1 - G)
  seed_growth     <- seed_g * rain # this is an addition to the model, basically saying that a bare field can still grow.
  # G_pre is the grass cover before grazing this season, so it is the starting grass plus everything that grew.
  G_pre <- min(1, G + logistic_growth + seed_growth)   # min just takes the minimum of the two so we are capping at 100%
  
  # 2. Then the animals graze
  demand    <- max(sum(A) * bite, 1e-12)               # cover the herd would like to eat (1e-12 just prevents dividing by 0 if there are 0 anumals)
  available <- 0.9 * G_pre                             # 10% of cover can't be eaten
  removed   <- min(available, demand)
  
  # 3. Report
  list(G = G_pre - removed,                            # cover left after grazing
       fed = removed / demand)                         # share of demand actually met
}

# ---- one community over time -------------------------------------------------
# Each herder holds animals A and cash E. Trait T = target herd size.
# Each year: rain -> grazing -> animals breed (if fed) or die (if hungry) -> wage income ->
# everyone compares an OBSERVED payoff with a random neighbour and may copy their T ->
# herders buy/sell animals toward T (can only buy what their cash allows).
simulate_community <- function(v = 0.1, N = 40, years = 200, rain_cv = 0.5,
                               bite = 0.0005, wage = 0.5, beta = 3, mut = 0.5,
                               compare = c("wealth", "growth"),
                               fixed_T = NULL, Tmax = 30) {
  compare <- match.arg(compare)
  E   <- rexp(N, rate = 1 / 3)                     # unequal starting cash (mean 3)
  A   <- rexp(N, rate = 1 / 3)                     # unequal starting animals (mean 3)
  T_i <- if (is.null(fixed_T)) runif(N, 0, 8) else rep(fixed_T, N)
  G   <- 0.8
  out <- matrix(NA_real_, years, 7,
                dimnames = list(NULL, c("year", "rain", "grass", "animals",
                                        "wealth", "gini", "T_mean")))
  
  for (t in seq_len(years)) {
    rain <- rlnorm(1, meanlog = -rain_cv^2 / 2, sdlog = rain_cv)
    P0   <- E + (1 + v) * A                        # observed wealth, season start
    
    s <- graze_season(G, A, rain, bite)
    G <- s$G
    A <- A * (1 + 0.30 * s$fed - 0.05 - 0.6 * (1 - s$fed))
    E <- E + wage
    P1 <- E + (1 + v) * A                          # observed wealth, season end
    
    if (is.null(fixed_T)) {
      # "wealth": copy people who LOOK richer (Clark's rule; rich people get copied)
      # "growth": copy people whose observed wealth GREW this season
      score  <- if (compare == "wealth") P1 else P1 / pmax(P0, 1e-9) - 1
      j      <- sample.int(N, N, replace = TRUE)   # each herder watches one random other
      p_copy <- plogis(beta * (score[j] - score) / (sd(score) + 1e-9))
      copy   <- runif(N) < p_copy
      T_i    <- pmin(pmax(ifelse(copy, T_i[j], T_i) + rnorm(N, 0, mut), 0), Tmax)
    }
    
    buy <- pmin(pmax(T_i - A, -A), E)              # sell excess, buy only with cash
    A <- A + buy
    E <- E - buy
    
    out[t, ] <- c(t, rain, G, sum(A), sum(E + A), gini(E + A), mean(T_i))
  }
  as_tibble(out)
}

# last 100 years summarised; "collapsed" = mean grass cover below 10%
summarise_run <- function(run) {
  run |> slice_tail(n = 100) |>
    summarise(grass = mean(grass), animals = mean(animals), wealth = mean(wealth),
              gini = mean(gini), T_mean = mean(T_mean)) |>
    mutate(collapsed = grass < 0.1)
}

# ---- Step 1: test the ecology alone (verification) ---------------------------
# Everyone keeps the same fixed herd target, no learning. Expect a sharp tipping point
# somewhere around T = 10-12 per herder (about 400-480 animals in total).
ecology_check <- expand_grid(T = c(4, 6, 8, 10, 12, 15), rep = 1:20) |>
  mutate(res = map(T, \(x) summarise_run(simulate_community(v = 0, fixed_T = x)))) |>
  unnest(res) |>
  group_by(T) |>
  summarise(grass = mean(grass), animals = mean(animals), .groups = "drop")

p_tip <- ggplot(ecology_check, aes(T, grass)) +
  geom_line(linewidth = 1, colour = "#7FA650") + geom_point() +
  labs(title = "The pasture has a tipping point",
       subtitle = "Everyone holds the same fixed target; no learning",
       x = "Herd target per herder", y = "Mean grass cover (last 100 years)") +
  theme_minimal()
ggsave("rung4_tipping.png", p_tip, width = 6, height = 4)

# ---- Step 2: add learning, sweep visibility v --------------------------------
runs <- expand_grid(v = c(0, 0.1, 0.25, 0.5, 1), compare = c("wealth", "growth"), rep = 1:40) |>
  mutate(res = pmap(list(v, compare), \(v, compare)
                    summarise_run(simulate_community(v = v, compare = compare)))) |>
  unnest(res)

by_v <- runs |>
  group_by(compare, v) |>
  summarise(collapsed = mean(collapsed), grass = mean(grass), wealth = mean(wealth),
            T_mean = mean(T_mean), n = n(), .groups = "drop") |>
  mutate(se = sqrt(collapsed * (1 - collapsed) / n))
print(by_v)

p_v <- ggplot(by_v, aes(v, collapsed, colour = compare)) +
  geom_line(linewidth = 1) + geom_point() +
  geom_errorbar(aes(ymin = collapsed - se, ymax = collapsed + se), width = 0.03) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_manual(values = c(wealth = "#B2182B", growth = "grey40"), name = "Herders copy...",
                      labels = c(wealth = "whoever looks richer", growth = "whoever grew most")) +
  labs(title = "How often does the pasture collapse?",
       subtitle = "40 repetitions per point; bars show one standard error",
       x = "Visibility bonus on animals (v)", y = "Share of runs ending collapsed") +
  theme_minimal() + theme(legend.position = "bottom")
ggsave("rung4_visibility.png", p_v, width = 7, height = 4.5)

# ---- Step 3: look at single histories ------------------------------------------
example <- map_dfr(c(0, 0.5), \(v) {
  set.seed(3)
  simulate_community(v = v, compare = "wealth") |> mutate(v = paste("v =", v))
})
p_ex <- example |>
  pivot_longer(c(grass, animals), names_to = "series", values_to = "value") |>
  ggplot(aes(year, value)) +
  geom_line(linewidth = 0.8) +
  facet_grid(series ~ v, scales = "free_y") +
  labs(title = "Same seed, same rain, different visibility", x = "Year", y = NULL) +
  theme_minimal()
ggsave("rung4_example.png", p_ex, width = 8, height = 5)
