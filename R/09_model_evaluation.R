# SCRIPT: 09_model_evaluation.R
# RESPONSIBILITY: Member 5
# PURPOSE: Evaluate Regression & Classification models and export summary tables
# ==============================================================================

library(tidyverse)
library(here)
library(caret)

dir.create(here("outputs", "model_results"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "plots"), recursive = TRUE, showWarnings = FALSE)

# 1. Load Saved Predictions & Models
reg_preds <- read.csv(here("outputs", "tables", "07_regression_predictions.csv"))
cls_preds <- read.csv(here("outputs", "tables", "08_classification_predictions.csv"), stringsAsFactors = TRUE)

rf_reg_model <- readRDS(here("outputs", "model_results", "rf_regression_model.rds"))
rf_cls_model <- readRDS(here("outputs", "model_results", "rf_classification_model.rds"))

# ------------------------------------------------------------------------------
# 2. Regression Evaluation
# ------------------------------------------------------------------------------
calc_reg_metrics <- function(actual, predicted, model_name) {
  rmse <- sqrt(mean((actual - predicted)^2))
  mae  <- mean(abs(actual - predicted))
  r2   <- cor(actual, predicted)^2
  data.frame(
    Model     = model_name,
    RMSE      = round(rmse, 4),
    MAE       = round(mae, 4),
    R_Squared = round(r2, 4)
  )
}

reg_eval_table <- bind_rows(
  calc_reg_metrics(reg_preds$Actual_Stress, reg_preds$LM_Predicted, "Multiple Linear Regression"),
  calc_reg_metrics(reg_preds$Actual_Stress, reg_preds$RF_Predicted, "Random Forest Regression (Tuned)")
)

cat("\n=== REGRESSION EVALUATION SUMMARY ===\n")
print(reg_eval_table)
write_csv(reg_eval_table, here("outputs", "model_results", "09_regression_evaluation_summary.csv"))
write_csv(reg_eval_table, here("outputs", "tables", "09_regression_evaluation_summary.csv"))

# ------------------------------------------------------------------------------
# 3. Classification Evaluation
# ------------------------------------------------------------------------------
cm_dt <- confusionMatrix(cls_preds$DT_Predicted, cls_preds$Actual_Activity)
cm_rf <- confusionMatrix(cls_preds$RF_Predicted, cls_preds$Actual_Activity)

extract_cls_metrics <- function(cm, model_name) {
  by_class <- as.data.frame(cm$byClass)
  data.frame(
    Model           = model_name,
    Accuracy        = round(as.numeric(cm$overall["Accuracy"]), 4),
    Kappa           = round(as.numeric(cm$overall["Kappa"]), 4),
    Macro_Precision = round(mean(by_class$Precision, na.rm = TRUE), 4),
    Macro_Recall    = round(mean(by_class$Recall, na.rm = TRUE), 4),
    Macro_F1        = round(mean(by_class$F1, na.rm = TRUE), 4)
  )
}

cls_eval_table <- bind_rows(
  extract_cls_metrics(cm_dt, "Decision Tree (Tuned)"),
  extract_cls_metrics(cm_rf, "Random Forest Classifier (Tuned)")
)

cat("\n=== CLASSIFICATION EVALUATION SUMMARY ===\n")
print(cls_eval_table)
write_csv(cls_eval_table, here("outputs", "model_results", "09_classification_evaluation_summary.csv"))
write_csv(cls_eval_table, here("outputs", "tables", "09_classification_evaluation_summary.csv"))

# Save Confusion Matrix Heatmap (Random Forest Classifier)
cm_df <- as.data.frame(cm_rf$table)
p_cm <- ggplot(cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), size = 5, fontface = "bold") +
  scale_fill_gradient(low = "#e0f3f8", high = "#08589e") +
  labs(
    title = "Confusion Matrix: Random Forest Classification (Test Set)",
    x = "Actual Activity Level",
    y = "Predicted Activity Level"
  ) +
  theme_minimal()

ggsave(here("outputs", "plots", "09_rf_confusion_matrix.png"), p_cm, width = 7, height = 5, dpi = 300)

# ------------------------------------------------------------------------------
# 4. Variable Importance Plots
# ------------------------------------------------------------------------------
imp_reg <- varImp(rf_reg_model)$importance %>%
  rownames_to_column("Variable") %>%
  rename(Importance = Overall)

p_imp_reg <- ggplot(imp_reg, aes(x = reorder(Variable, Importance), y = Importance)) +
  geom_col(fill = "#2b8cbe") +
  coord_flip() +
  labs(
    title = "Feature Importance: Predicting Stress Level (Random Forest)",
    x = "Predictor Variable",
    y = "Importance Score"
  ) +
  theme_minimal()

ggsave(here("outputs", "plots", "09_feature_importance_regression.png"), p_imp_reg, width = 8, height = 5, dpi = 300)

imp_cls <- varImp(rf_cls_model)$importance %>%
  rownames_to_column("Variable") %>%
  mutate(Overall = rowMeans(across(where(is.numeric))))

p_imp_cls <- ggplot(imp_cls, aes(x = reorder(Variable, Overall), y = Overall)) +
  geom_col(fill = "#31a354") +
  coord_flip() +
  labs(
    title = "Feature Importance: Predicting Activity Level (Random Forest)",
    x = "Predictor Variable",
    y = "Mean Importance Score"
  ) +
  theme_minimal()

ggsave(here("outputs", "plots", "09_feature_importance_classification.png"), p_imp_cls, width = 8, height = 5, dpi = 300)

cat("\n09_model_evaluation.R completed successfully!\n"
