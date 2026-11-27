# Mini model: cultural learning under delayed ecological feedback

library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(readr)
library(here)
library(patchwork)

set.seed(20261126)

out_dir <- here("output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

clip <- function(x, lower = 0, upper = 1) pmin(pmax(x, lower), upper)

default_pars <- list(
  periods              = 500,
  growth_rate          = 1.20,
  sustainable_harvest  = 0.05,
  exploitative_harvest = 0.32,
  learning_rate        = 0.35,
  signal_midpoint      = 0.50,  # resource level at which target conservation = 0.5
  signal_steepness     = 10
)

# ---- One run ---------------------------------------------------------------
# State: resource (0-1) and conservation (share of population conserving).
# Harvest is a fixed amount per period (not proportional to stock), so
# resource = 0 is absorbing: nothing regrows from zero.
simulate_one <- function(delay = 0,
                         initial_resource = 0.80,
                         initial_conservation = 0.50,
                         pars = default_pars) {
  with(pars, {
    resource     <- numeric(periods + 1)
    conservation <- numeric(periods + 1)
    resource[1]     <- initial_resource
    conservation[1] <- initial_conservation
    
    for (t in seq_len(periods)) {
      p <- conservation[t]
      mean_harvest <- p * sustainable_harvest + (1 - p) * exploitative_harvest
      
      resource[t + 1] <- clip(
        resource[t] + growth_rate * resource[t] * (1 - resource[t]) - mean_harvest
      )
      
      # People respond to the resource as it was `delay` periods ago.
      # SCARCITY raises the conservation target; abundance lowers it.
      observed_resource <- resource[max(1, t - delay)]
      target <- plogis(signal_steepness * (signal_midpoint - observed_resource))
      
      # Partial adjustment towards the target (adds ~1/learning_rate periods of lag).
      conservation[t + 1] <- (1 - learning_rate) * conservation[t] +
        learning_rate * target
    }
    
    tibble(time = 0:periods, resource, conservation, delay)
  })
}

summarise_run <- function(ts, burn_in = 300) {
  ts |>
    filter(time >= burn_in) |>
    summarise(
      mean_resource     = mean(resource),
      mean_conservation = mean(conservation),
      low_resource_share = mean(resource < 0.20),
      resource_sd       = sd(resource),
      collapsed         = last(resource) == 0   # stuck at zero = permanent collapse
    )
}

# ---- Example runs ------------------------------------------------------------
example_delays <- c(0, 5, 15, 30)
example_runs <- map_dfr(example_delays, simulate_one,
                        pars = modifyList(default_pars, list(periods = 300)))
write_csv(example_runs, file.path(out_dir, "example_timeseries.csv"))

# ---- Delay sweep -------------------------------------------------------------
n_reps <- 100

sweep <- expand_grid(delay = 0:30, replicate = seq_len(n_reps)) |>
  mutate(
    initial_resource     = runif(n(), 0.65, 0.95),
    initial_conservation = runif(n(), 0.30, 0.70),
    result = pmap(
      list(delay, initial_resource, initial_conservation),
      \(d, r0, p0) simulate_one(d, r0, p0) |> summarise_run()
    )
  ) |>
  unnest(result)

write_csv(sweep, file.path(out_dir, "delay_sweep_results.csv"))

aggregate_data <- sweep |>
  summarise(
    across(c(mean_resource, mean_conservation, low_resource_share, resource_sd), mean),
    collapse_rate = mean(collapsed),
    .by = delay
  )
write_csv(aggregate_data, file.path(out_dir, "delay_sweep_summary.csv"))

# ---- Figures -----------------------------------------------------------------
p_examples <- example_runs |>
  pivot_longer(c(resource, conservation), names_to = "variable", values_to = "value") |>
  ggplot(aes(time, value, colour = variable)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ delay, labeller = label_both) +
  scale_colour_manual(values = c(resource = "#1F5A99", conservation = "#A52A20")) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Time", y = NULL, colour = NULL,
       title = "Example runs by feedback delay") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

p_resource <- ggplot(sweep, aes(delay, mean_resource)) +
  geom_jitter(width = 0.15, height = 0, alpha = 0.2, size = 0.8, colour = "#1F5A99") +
  geom_line(data = aggregate_data, linewidth = 1, colour = "#1F5A99") +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = NULL, y = "Mean resource (t >= 300)") +
  theme_minimal(base_size = 12)

p_collapse <- ggplot(aggregate_data, aes(delay, collapse_rate)) +
  geom_line(linewidth = 1, colour = "#A52A20") +
  geom_point(colour = "#A52A20") +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Feedback delay (periods)", y = "Share of runs collapsed to zero") +
  theme_minimal(base_size = 12)

p_sweep <- (p_resource / p_collapse) +
  plot_annotation(title = "Delayed cultural learning and renewable-resource outcomes")

ggsave(file.path(out_dir, "example_runs.png"), p_examples, width = 9, height = 6, dpi = 200)
ggsave(file.path(out_dir, "delay_sweep.png"), p_sweep, width = 8, height = 8, dpi = 200)

message("Finished. Files written to: ", out_dir)