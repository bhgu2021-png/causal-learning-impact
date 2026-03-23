# Full analysis for interview case

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(modelsummary)
})

results_dir <- file.path(getwd(), "results")
fig_dir <- file.path(results_dir, "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

data_path <- file.path(results_dir, "simulated_learning_data.csv")
if (!file.exists(data_path)) {
  stop("Missing data file. Run scripts/01_simulate_data.R first.")
}

df <- read_csv(data_path, show_col_types = FALSE) %>%
  mutate(
    gain = post_score - baseline_score,
    group = if_else(treatment == 1, "Treatment", "Control")
  )

# 1) Naive comparison
naive_model <- lm(post_score ~ treatment, data = df)

# 2) DID-like formulation using gain score
# Since this is a two-period setup, the difference in mean gain is equivalent to DID.
did_model <- lm(gain ~ treatment, data = df)

# 3) Controlled regression with baseline
controlled_model <- lm(post_score ~ treatment + baseline_score, data = df)

# 4) RDD around the cutoff in a local bandwidth
bandwidth <- 8
rdd_df <- df %>% filter(abs(running) <= bandwidth)
rdd_model <- lm(post_score ~ threshold_treatment + running, data = rdd_df)

# 5) Heterogeneous effect by ability group
het_model <- lm(post_score ~ treatment * ability_group + baseline_score, data = df)

# Save regression summary
modelsummary(
  list(
    "Naive Comparison" = naive_model,
    "Gain DID" = did_model,
    "Controlled Regression" = controlled_model,
    "RDD (Local)" = rdd_model,
    "Heterogeneous Effects" = het_model
  ),
  output = file.path(results_dir, "model_summary.html")
)

# Export tidy estimates
all_estimates <- bind_rows(
  tidy(naive_model) %>% mutate(model = "Naive Comparison"),
  tidy(did_model) %>% mutate(model = "Gain DID"),
  tidy(controlled_model) %>% mutate(model = "Controlled Regression"),
  tidy(rdd_model) %>% mutate(model = "RDD (Local)"),
  tidy(het_model) %>% mutate(model = "Heterogeneous Effects")
)
write_csv(all_estimates, file.path(results_dir, "model_estimates.csv"))

# Executive summary table
executive_summary <- tibble(
  metric = c(
    "Naive post-score gap",
    "Average gain (control)",
    "Average gain (treatment)",
    "Gain DID estimate",
    "RDD local treatment estimate",
    "Mean estimated true effect"
  ),
  value = c(
    mean(df$post_score[df$treatment == 1]) - mean(df$post_score[df$treatment == 0]),
    mean(df$gain[df$treatment == 0]),
    mean(df$gain[df$treatment == 1]),
    coef(did_model)[["treatment"]],
    coef(rdd_model)[["threshold_treatment"]],
    mean(df$true_effect)
  )
)
write_csv(executive_summary, file.path(results_dir, "executive_summary.csv"))

# Plot 1: DID trend
plot_df <- df %>%
  group_by(group) %>%
  summarise(
    baseline = mean(baseline_score),
    post = mean(post_score),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(baseline, post), names_to = "time", values_to = "score")

p1 <- ggplot(plot_df, aes(x = time, y = score, group = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  labs(
    title = "Pre/Post Trend by Group",
    subtitle = "Naive visual gap mixes treatment effect with selection bias",
    x = NULL,
    y = "Average score"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(fig_dir, "did_trend.png"), p1, width = 8, height = 5, dpi = 300)

# Plot 2: RDD visualization
p2 <- ggplot(rdd_df, aes(x = baseline_score, y = post_score)) +
  geom_point(alpha = 0.20) +
  geom_vline(xintercept = 50, linetype = "dashed") +
  labs(
    title = "Regression Discontinuity Near the Treatment Threshold",
    subtitle = paste0("Local window: |baseline - cutoff| <= ", bandwidth),
    x = "Baseline score",
    y = "Post score"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(fig_dir, "rdd_plot.png"), p2, width = 8, height = 5, dpi = 300)

# Plot 3: Heterogeneous true effect by ability
p3 <- ggplot(df, aes(x = theta, y = true_effect)) +
  geom_point(alpha = 0.15) +
  geom_smooth(se = FALSE) +
  labs(
    title = "Treatment Effect Heterogeneity",
    subtitle = "Lower-ability students benefit more in this simulation",
    x = "Latent ability",
    y = "True treatment effect"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(fig_dir, "heterogeneous_effect.png"), p3, width = 8, height = 5, dpi = 300)

# Plot 4: Bias-adjusted gain concept
bias_adjust_model <- lm(gain ~ theta, data = df %>% filter(treatment == 0))
df <- df %>% mutate(
  expected_gain_no_treatment = predict(bias_adjust_model, newdata = df),
  adjusted_gain = gain - expected_gain_no_treatment
)

p4 <- ggplot(df, aes(x = adjusted_gain, fill = group)) +
  geom_histogram(alpha = 0.5, bins = 40, position = "identity") +
  labs(
    title = "Bias-Adjusted Gain Distribution",
    subtitle = "Illustrative measurement metric after adjusting for expected gain",
    x = "Adjusted gain",
    y = "Count"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(fig_dir, "adjusted_gain_distribution.png"), p4, width = 8, height = 5, dpi = 300)

# Save adjusted metric dataset
write_csv(df, file.path(results_dir, "analysis_output_with_adjusted_metric.csv"))

message("Saved outputs to results/")
message("- executive_summary.csv")
message("- model_estimates.csv")
message("- model_summary.html")
message("- analysis_output_with_adjusted_metric.csv")
message("- figures/*.png")
