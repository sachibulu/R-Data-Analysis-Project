
# SCRIPT: 09_model_evaluation.R
# RESPONSIBILITY: Member 5
# PURPOSE: Evaluate Regression & Classification models and export summary tables

library(tidyverse)
library(here)
library(caret)

dir.create(here("outputs", "model_results"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "plots"), recursive = TRUE, showWarnings = FALSE)

# 1. Load Saved Predictions & Models

reg_preds <- read.csv(
  here("outputs", "tables", "07_regression_predictions.csv")
)

cls_preds <- read.csv(
  here("outputs", "tables", "08_classification_predictions.csv"),
  stringsAsFactors = FALSE
)

rf_reg_model <- readRDS(
  here("outputs", "model_results", "rf_regression_model.rds")
)

rf_cls_model <- readRDS(
  here("outputs", "model_results", "rf_classification_model.rds")
)

# 2. Regression Evaluation

calc_reg_metrics <- function(actual, predicted, model_name) {
  
  rmse <- sqrt(mean((actual - predicted)^2, na.rm = TRUE))
  mae <- mean(abs(actual - predicted), na.rm = TRUE)
  r2 <- cor(actual, predicted, use = "complete.obs")^2
  
  data.frame(
    Model = model_name,
    RMSE = round(rmse, 4),
    MAE = round(mae, 4),
    R_Squared = round(r2, 4)
  )
}

reg_eval_table <- bind_rows(
  calc_reg_metrics(
    reg_preds$Actual_Stress,
    reg_preds$LM_Predicted,
    "Multiple Linear Regression"
  ),
  
  calc_reg_metrics(
    reg_preds$Actual_Stress,
    reg_preds$RF_Predicted,
    "Random Forest Regression (Tuned)"
  )
)

cat("\n=== REGRESSION EVALUATION SUMMARY ===\n")
print(reg_eval_table)

write_csv(
  reg_eval_table,
  here("outputs", "model_results", "09_regression_evaluation_summary.csv")
)

write_csv(
  reg_eval_table,
  here("outputs", "tables", "09_regression_evaluation_summary.csv")
)

# 3. Classification Evaluation

# Define a consistent order for all activity classes

activity_levels <- c(
  "Active",
  "Highly.Active",
  "Sedentary"
)

# Convert predictions and actual values into factors
# using the same three class levels

cls_preds$DT_Predicted <- factor(
  cls_preds$DT_Predicted,
  levels = activity_levels
)

cls_preds$RF_Predicted <- factor(
  cls_preds$RF_Predicted,
  levels = activity_levels
)

cls_preds$Actual_Activity <- factor(
  cls_preds$Actual_Activity,
  levels = activity_levels
)

# Generate confusion matrices

cm_dt <- confusionMatrix(
  data = cls_preds$DT_Predicted,
  reference = cls_preds$Actual_Activity
)

cm_rf <- confusionMatrix(
  data = cls_preds$RF_Predicted,
  reference = cls_preds$Actual_Activity
)

# Extract classification evaluation metrics



extract_cls_metrics <- function(cm, model_name) {
  
  by_class <- cm$byClass
  
  precision <- as.numeric(by_class["Pos Pred Value", ])
  recall <- as.numeric(by_class["Sensitivity", ])
  
  # Replace undefined metrics with zero
  precision[is.na(precision)] <- 0
  recall[is.na(recall)] <- 0
  
  # Calculate F1 score for each class
  f1 <- ifelse(
    precision + recall == 0,
    0,
    2 * precision * recall / (precision + recall)
  )
  
  data.frame(
    Model = model_name,
    Accuracy = round(as.numeric(cm$overall["Accuracy"]), 4),
    Kappa = round(as.numeric(cm$overall["Kappa"]), 4),
    Macro_Precision = round(mean(precision), 4),
    Macro_Recall = round(mean(recall), 4),
    Macro_F1 = round(mean(f1), 4)
  )
}

# Display confusion matrices

cat("\n=== DECISION TREE CONFUSION MATRIX ===\n")
print(cm_dt)

cat("\n=== RANDOM FOREST CONFUSION MATRIX ===\n")
print(cm_rf)

# 4. Save Confusion Matrix Heatmap
# Random Forest Classifier

cm_df <- as.data.frame(cm_rf$table)

p_cm <- ggplot(
  cm_df,
  aes(x = Reference, y = Prediction, fill = Freq)
) +
  geom_tile(color = "white")+
  geom_text(
    aes(label = Freq),
    size = 5,
    fontface = "bold"
  ) +
  scale_fill_gradient(
    low = "#e0f3f8",
    high = "#08589e"
  ) +
  labs(
    title = "Confusion Matrix: Random Forest Classification (Test Set)",
    x = "Actual Activity Level",
    y = "Predicted Activity Level"
  ) +
  theme_minimal()

ggsave(
  here("outputs", "plots", "09_rf_confusion_matrix.png"),
  p_cm,
  width = 7,
  height = 5,
  dpi = 300
)

# 5. Variable Importance Plots

# Regression Model Variable Importance

imp_reg <- varImp(rf_reg_model)$importance %>%
  rownames_to_column("Variable") %>%
  rename(Importance = Overall)

p_imp_reg <- ggplot(
  imp_reg,
  aes(x = reorder(Variable, Importance), y = Importance)
) +
  geom_col(fill = "#2b8cbe") +
  coord_flip() +
  labs(
    title = "Feature Importance: Predicting Stress Level (Random Forest)",
    x = "Predictor Variable",
    y = "Importance Score"
  ) +
  theme_minimal()

ggsave(
  here("outputs", "plots", "09_feature_importance_regression.png"),
  p_imp_reg,
  width = 8,
  height = 5,
  dpi = 300
)

# Classification Model Variable Importance

imp_cls <- varImp(rf_cls_model)$importance %>%
  rownames_to_column("Variable") %>%
  mutate(
    Overall = rowMeans(
      across(where(is.numeric)),
      na.rm = TRUE
    )
  )

p_imp_cls <- ggplot(
  imp_cls,
  aes(x = reorder(Variable, Overall), y = Overall)
) +
  geom_col(fill = "#31a354") +
  coord_flip() +
  labs(
    title = "Feature Importance: Predicting Activity Level (Random Forest)",
    x = "Predictor Variable",
    y = "Mean Importance Score"
  ) +
  theme_minimal()

ggsave(
  here("outputs", "plots", "09_feature_importance_classification.png"),
  p_imp_cls,
  width = 8,
  height = 5,
  dpi = 300
)

# 6. Export Completion Message

cat("\n09_model_evaluation.R completed successfully!\n")
