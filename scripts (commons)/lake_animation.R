# Animated lake: real level vs the level people are looking at
# Run once if needed:  install.packages(c("gganimate", "gifski", "here"))

# This is modeling water level because it is easier to visualise.

library(dplyr)
library(purrr)
library(ggplot2)
library(gganimate)
library(here)

# ---- The model pieces from the earlier steps -------------------------------
step <- function(R, H, r = 1.2) pmin(pmax(R + r * R * (1 - R) - H, 0), 1)

harvest_rule <- function(R) {
  conservation <- plogis(10 * (0.5 - R))   # low lake -> near 1, full lake -> near 0
  conservation * 0.05 + (1 - conservation) * 0.32
}

run_delay <- function(delay, R0 = 0.8, periods = 100) {
  R <- numeric(periods + 1); R[1] <- R0
  for (t in seq_len(periods)) {
    seen <- R[max(1, t - delay)]              # the lake level people are looking at
    R[t + 1] <- step(R[t], harvest_rule(seen))
  }
  tibble(time = 0:periods, R = R, delay = delay)
}

# ---- Choose a delay and build the data -------------------------------------
delay_to_show <- 12   

lake <- run_delay(delay = delay_to_show) |>
  mutate(seen = R[pmax(1, seq_along(R) - delay_to_show)])  # the old level people see

# ---- Draw the tank ----------------------------------------------------------
p <- ggplot(lake) +
  # the lake itself (blue), filled up to level R
  geom_rect(aes(ymax = R), xmin = 0, xmax = 1, ymin = 0, fill = "#4A90C2") +
  # the level people are looking at (dashed orange)
  geom_segment(aes(y = seen, yend = seen), x = -0.05, xend = 1.05,
               colour = "#E07B00", linetype = "dashed", linewidth = 1) +
  # tank outline
  annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
           fill = NA, colour = "grey30", linewidth = 1) +
  coord_cartesian(xlim = c(-0.1, 1.1), ylim = c(0, 1.05)) +
  labs(title = paste0("Delay = ", delay_to_show, " steps    |    Step {round(frame_time)}"),
       subtitle = "Blue: actual lake   Dashed orange: level people are looking at") +
  theme_void(base_size = 14) +
  transition_time(time)

anim <- animate(p, nframes = 101, fps = 10, width = 400, height = 520)

out_dir <- here("output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
anim_save(file.path(out_dir, paste0("lake_delay_", delay_to_show, ".gif")), anim)
anim