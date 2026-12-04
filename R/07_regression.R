# SCRIPT: 07_regression.R
# RESPONSIBILITY: Member 5
# PURPOSE: Train and tune Multiple Linear Regression & Random Forest Regression
# ==============================================================================

library(tidyverse)
library(here)
library(caret)
library(randomForest)

dir.create(here("outputs", "model_results"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "plots"), recursive = TRUE, showWarnings = FALSE)

# 1. Load Dataset
features_path <- here("data", "processed", "smartwatch_features.csv")
cleaned_path  <- here("data", "processed", "smartwatch_cleaned.csv")
raw_path      <- here("data", "raw", "smartwatch_uncleaned.csv")

if (file.exists(features_path)) {
  df <- read.csv(features_path, stringsAsFactors = FALSE)
  cat("Loaded feature dataset:", features_path, "\n")
} else if (file.exists(cleaned_path)) {
  df <- read.csv(cleaned_path, stringsAsFactors = FALSE)
  cat("Loaded cleaned dataset:", cleaned_path, "\n")
} else {
  df <- read.csv(raw_path, stringsAsFactors = FALSE)
  cat("Loaded raw dataset (fallback):", raw_path, "\n")
}

names(df) <- make.names(names(df))

# 2. Modelling Data Audit & Cleaning (Aligned with Member 4 thresholds)
df_reg <- df %>%
  mutate(
    # Stress Level: non-numeric ("Very High") -> NA, numeric 1-10 kept
    Stress.Level = suppressWarnings(as.numeric(trimws(as.character(Stress.Level)))),
    
    # Impossible physiological values -> NA (matching Member 4 rules)
    Heart.Rate..BPM. = ifelse(Heart.Rate..BPM. > 220, NA, Heart.Rate..BPM.),
    Sleep.Duration..hours. = suppressWarnings(as.numeric(Sleep.Duration..hours.)),
    Sleep.Duration..hours. = ifelse(Sleep.Duration..hours. < 0 | Sleep.Duration..hours. > 24, NA, Sleep.Duration..hours.),
    
    # Leftover "Nan" in Activity Level -> NA
    Activity.Level = trimws(as.character(Activity.Level)),
    Activity.Level = ifelse(Activity.Level %in% c("Nan", "NaN", "NA", ""), NA, Activity.Level)
  ) %>%
  # Drop identifier and duplicate target column (Activity_Category)
  select(-any_of(c("User.ID", "User_ID", "Activity_Category"))) %>%
  # Keep complete cases for valid supervised regression
  drop_na() %>%
  mutate(across(where(is.character), as.factor))

# 3. Train / Test Split (80% Train, 20% Test)
set.seed(123)
train_idx <- createDataPartition(df_reg$Stress.Level, p = 0.80, list = FALSE)
train_reg <- df_reg[train_idx, ]
test_reg  <- df_reg[-train_idx, ]

cat("Regression Dataset -> Train:", nrow(train_reg), "| Test:", nrow(test_reg), "\n")

# 4. Model A: Multiple Linear Regression (Baseline)
lm_model <- lm(Stress.Level ~ ., data = train_reg)
cat("\n--- MULTIPLE LINEAR REGRESSION SUMMARY ---\n")
print(summary(lm_model))

lm_preds <- predict(lm_model, newdata = test_reg)

# 5. Model B: Tuned Random Forest Regression (5-Fold Cross-Validation)
ctrl_reg <- trainControl(method = "cv", number = 5)
max_mtry <- min(5, ncol(train_reg) - 1)
rf_grid  <- expand.grid(mtry = 2:max_mtry)

set.seed(123)
rf_reg_model <- train(
  Stress.Level ~ .,
  data = train_reg,
  method = "rf",
  trControl = ctrl_reg,
  tuneGrid = rf_grid,
  ntree = 300,
  importance = TRUE
)

cat("\n--- RANDOM FOREST REGRESSION TUNING ---\n")
print(rf_reg_model)

rf_reg_preds <- predict(rf_reg_model, newdata = test_reg)

# 6. Save Models, Predictions & Actual vs Predicted Plot
saveRDS(lm_model, here("outputs", "model_results", "lm_regression_model.rds"))
saveRDS(rf_reg_model, here("outputs", "model_results", "rf_regression_model.rds"))

reg_predictions <- data.frame(
  Actual_Stress = test_reg$Stress.Level,
  LM_Predicted  = round(lm_preds, 4),
  RF_Predicted  = round(rf_reg_preds, 4)
)
write_csv(reg_predictions, here("outputs", "tables", "07_regression_predictions.csv"))

p_reg <- ggplot(reg_predictions, aes(x = Actual_Stress)) +
  geom_point(aes(y = LM_Predicted, color = "Multiple Linear Regression"), alpha = 0.65, size = 2) +
  geom_point(aes(y = RF_Predicted, color = "Random Forest Regression"), alpha = 0.65, size = 2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black") +
  labs(
    title = "Regression: Actual vs. Predicted Stress Level (Test Set)",
    x = "Actual Stress Level (1-10)",
    y = "Predicted Stress Level",
    color = "Model"
  ) +
  theme_minimal()

ggsave(here("outputs", "plots", "07_regression_actual_vs_pred.png"), p_reg, width = 8, height = 5, dpi = 300)
cat("\n07_regression.R completed successfully!\n")
