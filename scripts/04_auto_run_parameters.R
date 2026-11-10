time_to_extinction <- function(r_prey, hunt_rate) {
  sim  <- simulate_overkill(r_prey = r_prey, hunt_rate = hunt_rate, years = 2000)
  gone <- which(sim$prey == 0)
  if (length(gone) == 0) NA_real_ else min(gone) - 100   # years after arrival
}

sweep <- expand_grid(
  r_prey    = seq(0.01, 0.12, by = 0.005),
  hunt_rate = seq(0.5e-5, 10e-5, by = 0.5e-5)
) |>
  mutate(years_to_extinction = map2_dbl(r_prey, hunt_rate, time_to_extinction))

ggplot(sweep, aes(x = r_prey, y = hunt_rate * 1000, fill = years_to_extinction)) +
  geom_tile() +
  scale_fill_viridis(option = "magma", direction = -1, na.value = "grey90",
                     name = "Years to extinction") +
  labs(title = "How fast does a species disappear?",
       subtitle = "Grey = survives the 2,000-year simulation",
       x = "Prey reproduction rate (r)",
       y = "Share of herd killed per year\nat full human population") +
  theme_minimal()
