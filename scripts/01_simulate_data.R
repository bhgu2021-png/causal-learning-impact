# Simulate adaptive learning data with selection bias and heterogeneous treatment effects

suppressPackageStartupMessages({
  library(tidyverse)
})

set.seed(42)

n <- 5000

sim_data <- tibble(
  student_id = 1:n,
  theta = rnorm(n, mean = 0, sd = 1)
) %>%
  mutate(
    baseline_score = 50 + 10 * theta + rnorm(n, 0, 5),
    engagement = 20 + 8 * theta + rnorm(n, 0, 4),
    treatment_prob = plogis(theta),
    treatment = rbinom(n, 1, treatment_prob),
    true_effect = 5 - 2 * theta,
    post_score = baseline_score + treatment * true_effect + rnorm(n, 0, 5),
    ability_group = case_when(
      theta < -0.5 ~ "Low ability",
      theta > 0.5 ~ "High ability",
      TRUE ~ "Mid ability"
    ),
    running = baseline_score - 50,
    threshold_treatment = if_else(baseline_score >= 50, 1L, 0L)
  )

out_dir <- file.path(getwd(), "results")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

write_csv(sim_data, file.path(out_dir, "simulated_learning_data.csv"))
message("Saved: results/simulated_learning_data.csv")
