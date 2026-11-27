graze_year <- function(G, S, herd, rain, pressure = 1) {
  # G = grass cover, S = shrub cover (both 0-1); herd in livestock units (LSU)
  bite <- 0.004 * pressure                                     # forage one LSU needs per year
  grass_share <- G / (G + S + 1e-6)                            # goats eat whatever is around
  cattle_g <- herd[["cattle"]] * bite * G^2 / (G^2 + 0.25^2)   # cattle need tall grass
  sheep_g  <- herd[["sheep"]]  * bite * G / (G + 0.05)         # sheep crop grass to the root
  goats_g  <- herd[["goats"]]  * bite * grass_share * G / (G + 0.05)
  goats_s  <- herd[["goats"]]  * bite * (1 - grass_share) * S / (S + 0.05)
  
  G_new <- G + 0.8 * rain * G * (1 - G - S) + 0.005 - (cattle_g + sheep_g + goats_g)
  S_new <- S + 0.25 * S * (1 - G - S) - 0.05 * S + 0.001 - goats_s
  S_new <- pmin(pmax(S_new, 0), 1)
  G_new <- pmin(pmax(G_new, 0), 1 - S_new)                     # grass and shrubs share the ground
  list(G = G_new, S = S_new,
       fed = (cattle_g + sheep_g + goats_g + goats_s) / (bite * sum(unlist(herd))))
}

simulate_range <- function(cattle, sheep, goats, years = 100, rain_cv = 0.3,
                           adaptive = FALSE, seed = 7) {
  set.seed(seed)                                               # same rainfall for every herd
  herd <- list(cattle = cattle, sheep = sheep, goats = goats)
  rain <- rlnorm(years, meanlog = -rain_cv^2 / 2, sdlog = rain_cv)
  G <- 0.8; S <- 0.02
  out <- vector("list", years)
  for (t in 1:years) {
    s <- graze_year(G, S, herd, rain[t])
    G <- s$G; S <- s$S
    if (adaptive) herd <- map(herd, \(n) n * min(max(1 + 0.5 * (s$fed - 0.8), 0.5), 1.08))
    out[[t]] <- tibble(year = t, rain = rain[t], grass = G, shrub = S,
                       livestock = sum(unlist(herd)), fed = s$fed)
  }
  bind_rows(out)
}


herds <- tribble(
  ~mix,          ~cattle, ~sheep, ~goats,
  "Cattle only",   40,      0,      0,
  "Sheep-heavy",   10,     30,      0,
  "Goat-heavy",    10,      0,     30,
  "Mixed",         14,     13,     13
)

res <- herds |>
  mutate(sim = pmap(list(cattle, sheep, goats), simulate_range)) |>
  select(mix, sim) |>
  unnest(sim) |>
  mutate(mix = fct_inorder(mix))

p_rain <- res |>
  filter(mix == "Mixed") |>
  ggplot(aes(year, rain)) +
  geom_col(fill = "steelblue", width = 0.8) +
  geom_hline(yintercept = 1, linetype = "dotted") +
  labs(title = "Rainfall (1 = average year)", x = NULL, y = NULL) +
  theme_minimal()

p_land <- res |>
  pivot_longer(c(grass, shrub), names_to = "cover", values_to = "share") |>
  ggplot(aes(year, share, colour = cover)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ mix, nrow = 1) +
  scale_colour_manual(values = c(grass = "#7FA650", shrub = "#8C510A"), name = NULL) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Livestock effect on ground cover",
       x = "Year", y = "Ground cover") +
  theme_minimal() +
  theme(legend.position = "bottom")

p_rain / p_land + plot_layout(heights = c(1, 2.5))



final_grass <- function(cattle, sheep, goats) {
  sim <- simulate_range(cattle, sheep, goats, years = 100)
  mean(tail(sim$grass, 10))                     # average over the last decade
}

sweep_lso <- expand_grid(stocking    = seq(10, 60, by = 2.5),
                         sheep_share = seq(0, 1, by = 0.05)) |>
  mutate(grass = map2_dbl(stocking, sheep_share,
                          \(n, p) final_grass(cattle = n * (1 - p), sheep = n * p, goats = 0)))

ggplot(sweep_lso, aes(sheep_share, stocking, fill = grass)) +
  geom_tile() +
  scale_fill_viridis(labels = scales::percent, name = "Grass cover\nafter 100 yrs") +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Where does the rangeland tip over?",
       subtitle = "Herds of cattle and sheep, goats excluded",
       x = "Sheep share of the herd", y = "Livestock units on the range") +
  theme_minimal()



# animate a village

run_village <- function(cattle, sheep, goats, size = 41, years = 80, rain_cv = 0.3, seed = 7) {
  set.seed(seed)
  herd  <- list(cattle = cattle, sheep = sheep, goats = goats)
  cells <- expand_grid(x = 1:size, y = 1:size) |>
    mutate(dist     = sqrt((x - (size + 1) / 2)^2 + (y - (size + 1) / 2)^2),
           pressure = 3 * exp(-dist / 10))                       # heavier near the village
  G <- runif(nrow(cells), 0.6, 0.9); S <- runif(nrow(cells), 0, 0.05)   # patchy start
  rain <- rlnorm(years, meanlog = -rain_cv^2 / 2, sdlog = rain_cv)
  frames <- vector("list", years)
  for (t in 1:years) {
    local_rain <- rain[t] * rlnorm(nrow(cells), -0.02, 0.2)      # showers vary across the valley
    s <- graze_year(G, S, herd, local_rain, pressure = cells$pressure)
    G <- s$G; S <- s$S
    frames[[t]] <- mutate(cells, year = t, grass = G, shrub = S)
  }
  bind_rows(frames)
}

villages <- bind_rows(
  run_village(cattle = 40, sheep = 0,  goats = 0) |> mutate(village = "Cattle village"),
  run_village(cattle = 10, sheep = 30, goats = 0) |> mutate(village = "Sheep village")
) |>
  mutate(state = case_when(
    shrub > 0.4 ~ "Shrub-encroached",
    grass > 0.6 ~ "Healthy grassland",
    grass > 0.2 ~ "Grazed down",
    TRUE        ~ "Bare"),
    state = factor(state, levels = c("Healthy grassland", "Grazed down",
                                     "Bare", "Shrub-encroached")))

range_colours <- c("Healthy grassland" = "#7FA650", "Grazed down" = "#D9C77E",
                   "Bare" = "#B5A898", "Shrub-encroached" = "#8C510A")

anim_lso <- ggplot(villages, aes(x, y, fill = state)) +
  geom_raster() +
  annotate("point", x = 21, y = 21, shape = 15, size = 3) +
  facet_wrap(~ village) +
  scale_fill_manual(values = range_colours, name = NULL, drop = FALSE) +
  coord_equal() +
  theme_void() +
  theme(legend.position = "bottom") +
  labs(title = "Year {current_frame}", subtitle = "Black square = village kraal") +
  transition_manual(year)

animate(anim_lso, nframes = 80, fps = 10, width = 800, height = 450)
anim_save("output/piosphere.gif")