
# PROJECT: Smartwatch Health Analytics
# SCRIPT: Model Comparison
# PURPOSE:
#   1. Compare regression models
#   2. Compare classification models
#   3. Identify the best-performing model for each task
#   4. Generate model comparison tables
#   5. Generate model comparison visualisations
#   6. Export final comparison results

library(ggplot2)
library(dplyr)
library(tidyr)

# Define project paths

regression_file <- "outputs/model_results/09_regression_evaluation_summary.csv"

classification_file <- "outputs/model_results/09_classification_evaluation_summary.csv"

results_dir <- "outputs/model_results"
plots_dir <- "outputs/plots"

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(plots_dir, recursive = TRUE, showWarnings = FALSE)

# Load evaluation results

if (!file.exists(regression_file)) {
  stop("Regression evaluation file not found: ", regression_file)
}

if (!file.exists(classification_file)) {
  stop("Classification evaluation file not found: ", classification_file)
}

regression_results <- read.csv(regression_file)

classification_results <- read.csv(classification_file)

cat("\n=== LOADED MODEL EVALUATION RESULTS ===\n")

print(regression_results)
print(classification_results)


# REGRESSION MODEL COMPARISON

cat("\n=== REGRESSION MODEL COMPARISON ===\n")

regression_comparison <- regression_results %>%
  arrange(RMSE, MAE) %>%
  mutate(
    Rank = row_number(),
    Performance = ifelse(
      Rank == 1,
      "Best Performing Model",
      "Second Best Model"
    )
  ) %>%
  select(
    Rank,
    Model,
    RMSE,
    MAE,
    R_Squared,
    Performance
  )

print(regression_comparison)

# Identify the best regression model

best_regression <- regression_comparison %>%
  slice(1)

cat("\nBest Regression Model:\n")
print(best_regression)


# CLASSIFICATION MODEL COMPARISON

cat("\n=== CLASSIFICATION MODEL COMPARISON ===\n")

classification_comparison <- classification_results %>%
  arrange(
    desc(Accuracy),
    desc(Macro_Recall)
  ) %>%
  mutate(
    Rank = row_number(),
    Performance = ifelse(
      Rank == 1,
      "Best Performing Model",
      "Second Best Model"
    )
  ) %>%
  select(
    Rank,
    Model,
    Accuracy,
    Kappa,
    Macro_Recall,
    Performance
  )

print(classification_comparison)

# Identify the best classification model

best_classification <- classification_comparison %>%
  slice(1)

cat("\nBest Classification Model:\n")
print(best_classification)


# OVERALL MODEL COMPARISON

cat("\n=== OVERALL MODEL COMPARISON ===\n")

regression_overall <- regression_comparison %>%
  mutate(
    Task = "Regression",
    Primary_Metric = "RMSE",
    Primary_Metric_Value = RMSE,
    Best_in_Task = Rank == 1
  ) %>%
  select(
    Task,
    Model,
    Primary_Metric,
    Primary_Metric_Value,
    Best_in_Task
  )

classification_overall <- classification_comparison %>%
  mutate(
    Task = "Classification",
    Primary_Metric = "Accuracy",
    Primary_Metric_Value = Accuracy,
    Best_in_Task = Rank == 1
  ) %>%
  select(
    Task,
    Model,
    Primary_Metric,
    Primary_Metric_Value,
    Best_in_Task
  )

overall_comparison <- bind_rows(
  regression_overall,
  classification_overall
)

print(overall_comparison)


# VISUALISATION 1: REGRESSION MODEL COMPARISON

regression_plot_data <- regression_results %>%
  select(Model, RMSE, MAE, R_Squared) %>%
  pivot_longer(
    cols = c(RMSE, MAE, R_Squared),
    names_to = "Metric",
    values_to = "Value"
  )

regression_plot <- ggplot(
  regression_plot_data,
  aes(x = Model, y = Value, fill = Model)
) +
  geom_col(width = 0.65) +
  facet_wrap(
    ~ Metric,
    scales = "free_y"
  ) +
  labs(
    title = "Regression Model Performance Comparison",
    subtitle = "Comparison of RMSE, MAE and R-squared",
    x = "Regression Model",
    y = "Metric Value"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    ),
    legend.position = "none"
  )

print(regression_plot)

ggsave(
  filename = file.path(
    plots_dir,
    "10_regression_model_comparison.png"
  ),
  plot = regression_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# VISUALISATION 2: CLASSIFICATION MODEL COMPARISON

classification_plot_data <- classification_results %>%
  select(
    Model,
    Accuracy,
    Kappa,
    Macro_Recall
  ) %>%
  pivot_longer(
    cols = c(
      Accuracy,
      Kappa,
      Macro_Recall
    ),
    names_to = "Metric",
    values_to = "Value"
  )

classification_plot <- ggplot(
  classification_plot_data,
  aes(x = Model, y = Value, fill = Model)
) +
  geom_col(width = 0.65) +
  facet_wrap(
    ~ Metric,
    scales = "free_y"
  ) +
  labs(
    title = "Classification Model Performance Comparison",
    subtitle = "Comparison of Accuracy, Kappa and Macro Recall",
    x = "Classification Model",
    y = "Metric Value"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    ),
    legend.position = "none"
  )

print(classification_plot)

ggsave(
  filename = file.path(
    plots_dir,
    "10_classification_model_comparison.png"
  ),
  plot = classification_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# VISUALISATION 3: OVERALL MODEL COMPARISON

# Calculate relative performance scores.
# Regression: lower RMSE receives a higher score.
# Classification: higher accuracy receives a higher score.
# Scores are relative within each analytical task.

regression_scores <- regression_comparison %>%
  mutate(
    Relative_Score = min(RMSE) / RMSE * 100
  ) %>%
  select(Task = Performance, Model, Relative_Score) %>%
  mutate(Task = "Regression")

classification_scores <- classification_comparison %>%
  mutate(
    Relative_Score = Accuracy / max(Accuracy) * 100
  ) %>%
  select(Model, Relative_Score) %>%
  mutate(Task = "Classification")

overall_plot_data <- bind_rows(
  regression_scores,
  classification_scores
)

overall_plot <- ggplot(
  overall_plot_data,
  aes(
    x = Model,
    y = Relative_Score,
    fill = Task
  )
) +
  geom_col(width = 0.65) +
  facet_wrap(
    ~ Task,
    scales = "free_x"
  ) +
  labs(
    title = "Overall Model Performance Overview",
    subtitle = "Relative performance within each analytical task",
    x = "Model",
    y = "Relative Performance Score (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    ),
    legend.position = "none"
  )

print(overall_plot)

ggsave(
  filename = file.path(
    plots_dir,
    "10_overall_model_comparison.png"
  ),
  plot = overall_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# EXPORT COMPARISON TABLES

write.csv(
  regression_comparison,
  file.path(
    results_dir,
    "10_regression_model_comparison.csv"
  ),
  row.names = FALSE
)

write.csv(
  classification_comparison,
  file.path(
    results_dir,
    "10_classification_model_comparison.csv"
  ),
  row.names = FALSE
)

write.csv(
  overall_comparison,
  file.path(
    results_dir,
    "10_overall_model_comparison.csv"
  ),
  row.names = FALSE
)


# FINAL MODEL COMPARISON SUMMARY

cat("FINAL MODEL COMPARISON SUMMARY\n")

cat("\nBest Regression Model:\n")
cat(as.character(best_regression$Model), "\n")

cat("\nBest Classification Model:\n")
cat(as.character(best_classification$Model), "\n")

cat("\nAll comparison tables and visualisations exported successfully.\n")

cat("\n10_model_comparison.R completed successfully!\n")
