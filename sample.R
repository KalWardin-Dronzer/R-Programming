# Simulate multiple runs and plot cumulative proportion vs toss number
set.seed(2025)

library(ggplot2)
library(dplyr)
library(tidyr)

true_p <- 0.5
n_tosses <- 500     # number of tosses per run (x-axis)
n_runs <- 20        # number of different j values (independent runs)
eps <- 0.05         # optional epsilon band to visualize

# Simulate: create a matrix of size n_runs x n_tosses of 0/1 tosses
toss_matrix <- matrix(rbinom(n_runs * n_tosses, size = 1, prob = true_p),
                      nrow = n_runs, ncol = n_tosses, byrow = TRUE)

# Compute cumulative proportions for each run
cum_props <- t(apply(toss_matrix, 1, function(x) cumsum(x) / seq_along(x)))

# Convert to long tidy dataframe
df <- as.data.frame(cum_props)
colnames(df) <- paste0("toss_", seq_len(n_tosses))
df$run <- paste0("run_", seq_len(n_runs))

df_long <- df %>%
  pivot_longer(cols = starts_with("toss_"),
               names_to = "toss",
               values_to = "cum_prop") %>%
  mutate(toss_number = as.integer(sub("toss_", "", toss))) %>%
  select(run, toss_number, cum_prop)

# Compute summary (mean and quantiles) across runs for each toss_number
summary_df <- df_long %>%
  group_by(toss_number) %>%
  summarise(mean_prop = mean(cum_prop),
            p10 = quantile(cum_prop, 0.10),
            p90 = quantile(cum_prop, 0.90)) %>%
  ungroup()

# Plot: many runs (thin lines), mean (thicker), and 10-90% ribbon
p1 <- ggplot() +
  geom_line(data = df_long, aes(x = toss_number, y = cum_prop, group = run),
            size = 0.4, alpha = 0.6) +
  geom_ribbon(data = summary_df, aes(x = toss_number, ymin = p10, ymax = p90),
              fill = "grey70", alpha = 0.3) +
  geom_line(data = summary_df, aes(x = toss_number, y = mean_prop),
            size = 1.0) +
  geom_hline(yintercept = true_p, color = "red", linetype = "dashed") +
  geom_hline(yintercept = true_p + eps, color = "grey40", linetype = "dotted") +
  geom_hline(yintercept = true_p - eps, color = "grey40", linetype = "dotted") +
  labs(title = paste0("Cumulative Proportion of Heads for ", n_runs, " Runs (each ", n_tosses, " tosses)"),
       x = "Number of tosses (n)", y = "Cumulative proportion of heads") +
  theme_minimal()

print(p1)