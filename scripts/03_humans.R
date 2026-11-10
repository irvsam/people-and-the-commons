# now we add a human population to the model. equation N_{t+1} = N_t + r N_t \left(1 - \frac{N_t}{K}\right) - a H_t N_t


simulate_overkill <- function(r_prey, K_prey = 10000,
                              hunt_rate = 3e-5, arrival = 100,
                              r_human = 0.03, K_human = 1000,
                              years = 800) {
  N <- numeric(years); H <- numeric(years)
  N[1] <- K_prey; H[1] <- 0
  for (t in 2:years) {
    if (t == arrival) H[t - 1] <- 10          # 10 people walk in
    H[t] <- H[t - 1] + r_human * H[t - 1] * (1 - H[t - 1] / K_human)
    growth  <- r_prey * N[t - 1] * (1 - N[t - 1] / K_prey)
    harvest <- hunt_rate * H[t - 1] * N[t - 1]
    N[t] <- max(N[t - 1] + growth - harvest, 0)
    if (N[t] < 1) N[t] <- 0                    # fewer than 1 animal = extinct
  }
  tibble(year = 1:years, prey = N, humans = H)
}

species <- tibble(
  species = c("Mammoth", "Horse", "Deer"),
  r_prey  = c(0.02, 0.08, 0.25)
)

runs <- species |>
  mutate(sim = map(r_prey, \(r) simulate_overkill(r_prey = r))) |>
  unnest(sim) |>
  mutate(species = factor(species, levels = c("Mammoth", "Horse", "Deer")))


p_humans <- runs |>
  filter(species == "Mammoth") |>
  ggplot(aes(year, humans)) +
  geom_area(fill = "grey60") +
  labs(title = "Humans arrive in year 100", x = NULL, y = "Humans") +
  theme_minimal()

p_prey <- ggplot(runs, aes(year, prey, colour = species)) +
  geom_line(linewidth = 1) +
  geom_vline(xintercept = 100, linetype = "dotted") +
  facet_wrap(~ species, ncol = 3) +
  scale_colour_viridis_d(end = 0.8, guide = "none") +
  labs(title = "Animal populations over time",
       x = "Year", y = "Population") +
  theme_minimal()

p_humans / p_prey + plot_layout(heights = c(1, 2))