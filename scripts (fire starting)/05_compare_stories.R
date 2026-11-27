run_landscape <- function(size = 40, steps = 500,
                          spread_prob = 0.08,  # chance humans move into a neighbouring cell
                          hunt = 0.04,         # share of megafauna killed per occupied cell per step
                          fire_prob = 0.03,    # chance humans burn a forested cell per step
                          lightning = 0.002,   # natural fire, no humans needed
                          r = 0.02, K = 100,
                          save_every = 5) {
  forest <- matrix(rbinom(size^2, 1, 0.3), size, size)  # 1 = forest, 0 = grassland
  mega   <- ifelse(forest == 1, K * 0.4, K)             # megafauna per cell, at capacity
  humans <- matrix(0, size, size)
  humans[size, 1] <- 1                                  # arrival in the bottom-left corner
  frames <- list()
  
  for (t in 1:steps) {
    # 1. Humans spread to the four neighbouring cells
    nbrs  <- rbind(humans[-1, ], 0) + rbind(0, humans[-size, ]) +
      cbind(humans[, -1], 0) + cbind(0, humans[, -size])
    newly <- (humans == 0) & (matrix(runif(size^2), size) < 1 - (1 - spread_prob)^nbrs)
    humans[newly] <- 1
    
    # 2. Megafauna grow (more food on grassland) and get hunted
    K_cell <- ifelse(forest == 1, K * 0.4, K)
    mega   <- mega + r * mega * (1 - mega / K_cell) - hunt * humans * mega
    mega[mega < 1] <- 0
    
    # 3. Grazers keep land open; without them forest creeps back
    regrow <- 0.02 * (1 - mega / K)
    forest[forest == 0 & runif(size^2) < regrow] <- 1
    
    # 4. Fire: lightning anywhere, plus deliberate burning where humans live
    burn <- forest == 1 & runif(size^2) < lightning + fire_prob * humans
    forest[burn] <- 0
    
    # Save a snapshot every few steps as a tidy table (one row per cell)
    if (t %% save_every == 0) {
      frames[[length(frames) + 1]] <- expand_grid(y = 1:size, x = 1:size) |>
        mutate(step   = t,
               forest = as.vector(t(forest[size:1, ])),
               mega   = as.vector(t(mega[size:1, ])),
               humans = as.vector(t(humans[size:1, ])))
    }
  }
  bind_rows(frames)
}



# Run them

scenarios <- tribble(
  ~scenario,           ~hunt, ~fire_prob,
  "Hunting only",       0.04,  0,
  "Burning only",       0,     0.03,
  "Hunting + burning",  0.04,  0.03
)

worlds <- scenarios |>
  mutate(sim = map2(hunt, fire_prob, \(h, f) run_landscape(hunt = h, fire_prob = f))) |>
  select(scenario, sim) |>
  unnest(sim) |>
  mutate(state = case_when(
    forest == 1 ~ "Forest",
    mega > 30   ~ "Grassland with megafauna",
    TRUE        ~ "Grassland, megafauna gone"
  ))

# Plot them

trends <- worlds |>
  group_by(scenario, step) |>
  summarise(Megafauna      = mean(mega) / 100,
            `Forest cover` = mean(forest),
            .groups = "drop") |>
  pivot_longer(c(Megafauna, `Forest cover`), names_to = "measure", values_to = "share")

ggplot(trends, aes(step, share, colour = scenario)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ measure) +
  scale_colour_manual(values = c("Hunting only"      = "#B2182B",
                                 "Burning only"      = "#E08214",
                                 "Hunting + burning" = "black"), name = NULL) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Three different outcomes",
       x = "Time step", y = "Share of maximum") +
  theme_minimal() +
  theme(legend.position = "bottom")


# Map them

landscape_colours <- c("Forest"                    = "#2E5E3A",
                       "Grassland with megafauna"  = "#E1A95F",
                       "Grassland, megafauna gone" = "#C9C3B6")

worlds |>
  filter(step == max(step)) |>
  ggplot(aes(x, y, fill = state)) +
  geom_raster() +
  facet_wrap(~ scenario) +
  scale_fill_manual(values = landscape_colours, name = NULL) +
  coord_equal() +
  theme_void() +
  theme(legend.position = "bottom") +
  labs(title = "The landscape after 500 steps")


# Animation

world <- worlds |> filter(scenario == "Hunting + burning")

anim <- ggplot(world, aes(x, y, fill = state)) +
  geom_raster() +
  geom_point(data = filter(world, humans == 1), aes(x, y), inherit.aes = FALSE,
             size = 0.4, colour = "black", alpha = 0.4) +
  scale_fill_manual(values = landscape_colours, name = NULL) +
  coord_equal() +
  theme_void() +
  labs(title = "Step {current_frame}",
       subtitle = "Black dots = cells occupied by humans") +
  transition_manual(step)

animate(anim, nframes = 100, fps = 10, width = 600, height = 500)
anim_save("../output/extinction_front.gif")