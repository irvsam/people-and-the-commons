# Mini model: cultural learning under delayed ecological feedback
# Base R only. Run with: Rscript cpr_delayed_learning.R

set.seed(20261126)

out_dir <- "/home/sandbox/r_cpr_model"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

clip <- function(x, lower = 0, upper = 1) {
  pmin(pmax(x, lower), upper)
}

simulate_one <- function(delay = 0,
                         periods = 500,
                         initial_resource = 0.80,
                         initial_conservation = 0.50,
                         growth_rate = 1.20,
                         sustainable_harvest = 0.05,
                         exploitative_harvest = 0.32,
                         learning_rate = 0.35,
                         payoff_noise = 0.03) {
  resource <- numeric(periods + 1)
  conservation <- numeric(periods + 1)
  payoff_s <- numeric(periods)
  payoff_e <- numeric(periods)

  resource[1] <- initial_resource
  conservation[1] <- initial_conservation

  for (t in seq_len(periods)) {
    p <- conservation[t]
    mean_harvest <- p * sustainable_harvest + (1 - p) * exploitative_harvest

    # Renewable-resource dynamics.
    resource_next <- resource[t] +
      growth_rate * resource[t] * (1 - resource[t]) - mean_harvest
    resource[t + 1] <- clip(resource_next)

    # Stylised strategy payoffs.
    # Conservation is relatively attractive when the resource is scarce;
    # exploitation is attractive when the resource is abundant.
    payoff_s[t] <- 0.30 * (1 - resource[t]) + 0.15 +
      rnorm(1, 0, payoff_noise)
    payoff_e[t] <- 0.55 * resource[t] + rnorm(1, 0, payoff_noise)

    # Cultural learners imitate the conservation norm when the delayed
    # ecological signal indicates a healthy resource.
    observed_t <- max(1, t - delay)
    observed_resource <- resource[observed_t]
    conservation_target <- plogis(10 * (0.50 - observed_resource))
    conservation[t + 1] <- (1 - learning_rate) * conservation[t] +
      learning_rate * conservation_target
  }

  data.frame(
    time = 0:periods,
    resource = resource,
    conservation = conservation,
    delay = delay
  )
}

summarise_run <- function(ts, burn_in = 300) {
  keep <- ts$time >= burn_in
  data.frame(
    delay = unique(ts$delay),
    mean_resource = mean(ts$resource[keep]),
    mean_conservation = mean(ts$conservation[keep]),
    resource_crash_share = mean(ts$resource[keep] < 0.20),
    resource_sd = sd(ts$resource[keep])
  )
}

# One illustrative run for each of three delays.
example_delays <- c(0, 5, 15, 30)
example_runs <- do.call(rbind, lapply(example_delays, function(d) {
  simulate_one(delay = d, periods = 300)
}))
write.csv(example_runs,
          file.path(out_dir, "example_timeseries.csv"),
          row.names = FALSE)

# Repeated runs make the delay comparison less dependent on one random draw.
delay_values <- 0:30
n_reps <- 100
all_summaries <- vector("list", length(delay_values) * n_reps)
index <- 1

for (d in delay_values) {
  for (rep in seq_len(n_reps)) {
    ts <- simulate_one(
      delay = d,
      periods = 500,
      initial_resource = runif(1, 0.65, 0.95),
      initial_conservation = runif(1, 0.30, 0.70)
    )
    summary_row <- summarise_run(ts)
    summary_row$replicate <- rep
    all_summaries[[index]] <- summary_row
    index <- index + 1
  }
}

summary_data <- do.call(rbind, all_summaries)
write.csv(summary_data,
          file.path(out_dir, "delay_sweep_results.csv"),
          row.names = FALSE)

# Aggregate for a compact report table.
aggregate_data <- aggregate(
  cbind(mean_resource, mean_conservation, resource_crash_share, resource_sd) ~ delay,
  data = summary_data,
  FUN = mean
)
write.csv(aggregate_data,
          file.path(out_dir, "delay_sweep_summary.csv"),
          row.names = FALSE)

# Base-R figure: ecological state and cultural composition under different delays.
png(file.path(out_dir, "delay_sweep.png"), width = 1800, height = 1200, res = 180)
par(mfrow = c(2, 1), mar = c(4, 4, 2, 1), oma = c(0, 0, 2, 0))

plot(NULL,
     xlim = range(summary_data$delay),
     ylim = c(0, 1),
     xlab = "Feedback delay (periods)",
     ylab = "Mean resource, final 100 periods")
for (d in delay_values) {
  y <- summary_data$mean_resource[summary_data$delay == d]
  points(rep(d, length(y)), y, pch = 16, cex = 0.35,
         col = rgb(0.20, 0.40, 0.70, 0.25))
}
lines(aggregate_data$delay, aggregate_data$mean_resource, lwd = 2,
      col = "#1F5A99")

plot(NULL,
     xlim = range(summary_data$delay),
     ylim = c(0, 1),
     xlab = "Feedback delay (periods)",
     ylab = "Share of low-resource periods")
for (d in delay_values) {
  y <- summary_data$resource_crash_share[summary_data$delay == d]
  points(rep(d, length(y)), y, pch = 16, cex = 0.35,
         col = rgb(0.75, 0.20, 0.15, 0.25))
}
lines(aggregate_data$delay, aggregate_data$resource_crash_share, lwd = 2,
      col = "#A52A20")

mtext("Mini CPR model: delayed cultural learning and renewable-resource outcomes",
      outer = TRUE, cex = 1.05, font = 2)
dev.off()

cat("Finished. Files written to:", out_dir, "\n")
cat("Key output: delay_sweep_summary.csv and delay_sweep.png\n")
