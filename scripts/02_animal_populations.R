# starting with one simple population of slow breeding mammals - like mammoths
# latex equation: N_{t+1} = N_t + r N_t \left(1 - \frac{N_t}{K}\right) 

# r is the yearly growth rate (low for big, slow-breeding animals) and K is how many animals the landscape can support

logistic_growth <- function(N0, r, K, years) {
  N <- numeric(years)          # empty vector to fill
  N[1] <- N0
  for (t in 2:years) {
    N[t] <- N[t - 1] + r * N[t - 1] * (1 - N[t - 1] / K)
  }
  tibble(year = 1:years, N = N)
}

# mammoths get a pretty low value for r because they breed slowly. setting carrying capacity to 10 000
mammoths <- logistic_growth(N0 = 100, r = 0.02, K = 10000, years = 600)


ggplot(mammoths, aes(x = year, y = N)) +
  geom_line(linewidth = 1, colour = "sienna") +
  geom_hline(yintercept = 10000, linetype = "dashed") +
  labs(title = "A mammoth population grows towards carrying capacity",
       x = "Year", y = "Population") +
  theme_minimal()
