# SCRIPT: 08_classification.R
# RESPONSIBILITY: Member 5
# PURPOSE: Train and tune Decision Tree & Random Forest Classifiers
# ==============================================================================

library(tidyverse)
library(here)
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)

dir.create(here("outputs", "model_results"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "tables"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "plots"), recursive = TRUE, showWarnings = FALSE)

# 1. Load Dataset (Prioritizes Member 3 -> Member 2 -> Raw fallback)
features_path <- here("data", "processed", "smartwatch_features.csv")
cleaned_path  <- here("data", "processed", "smartwatch_cleaned.csv")
raw_path      <- here("data", "raw", "smartwatch_uncleaned.csv")

if (file.exists(features_path)) {
  df <- read.csv(features_path, stringsAsFactors = FALSE)
  cat("Loaded Member 3 feature dataset:", features_path, "\n")
} else if (file.exists(cleaned_path)) {
  df <- read.csv(cleaned_path, stringsAsFactors = FALSE)
  cat("Loaded Member 2 cleaned dataset:", cleaned_path, "\n")
} else {
  df <- read.csv(raw_path, stringsAsFactors = FALSE)
  cat("Loaded raw dataset (fallback):", raw_path, "\n")
}

names(df) <- make.names(names(df))

# 2. Modelling Data Audit & Cleaning
# IMPORTANT: Exclude User.ID and Activity_Category (exact duplicate of Activity.Level)
df_cls <- df %>%
  mutate(
    Stress.Level = suppressWarnings(as.numeric(trimws(as.character(Stress.Level)))),
    Heart.Rate..BPM. = ifelse(Heart.Rate..BPM. > 220, NA, Heart.Rate..BPM.),
    Sleep.Duration..hours. = suppressWarnings(as.numeric(Sleep.Duration..hours.)),
    Sleep.Duration..hours. = ifelse(Sleep.Duration..hours. < 0 | Sleep.Duration..hours. > 24, NA, Sleep.Duration..hours.),
    Activity.Level = trimws(as.character(Activity.Level)),
    Activity.Level = ifelse(Activity.Level %in% c("Nan", "NaN", "NA", ""), NA, Activity.Level)
  ) %>%
  select(-any_of(c("User.ID", "User_ID", "Activity_Category"))) %>%
  drop_na() %>%
  mutate(
    Activity.Level = factor(make.names(Activity.Level)),
    across(where(is.character), as.factor)
  )

# 3. Stratified Train / Test Split (80% Train, 20% Test)
set.seed(123)
train_idx <- createDataPartition(df_cls$Activity.Level, p = 0.80, list = FALSE)
train_cls <- df_cls[train_idx, ]
test_cls  <- df_cls[-train_idx, ]

cat("Classification Dataset -> Train:", nrow(train_cls), "| Test:", nrow(test_cls), "\n")

# 4. Model A: Tuned Decision Tree Classification (5-Fold Cross-Validation)
ctrl_cls <- trainControl(method = "cv", number = 5)
dt_grid  <- expand.grid(cp = seq(0.005, 0.05, by = 0.005))

set.seed(123)
dt_model <- train(
  Activity.Level ~ .,
  data = train_cls,
  method = "rpart",
  trControl = ctrl_cls,
  tuneGrid = dt_grid
)

cat("\n--- DECISION TREE TUNING ---\n")
print(dt_model)
dt_preds <- predict(dt_model, newdata = test_cls)

# Save Decision Tree Diagram
png(here("outputs", "plots", "08_decision_tree_plot.png"), width = 1000, height = 700, res = 150)
rpart.plot(dt_model$finalModel, main = "Tuned Decision Tree for Activity Level", extra = 104)
dev.off()

# 5. Model B: Tuned Random Forest Classification (5-Fold Cross-Validation)
max_mtry_cls <- min(5, ncol(train_cls) - 1)
rf_cls_grid  <- expand.grid(mtry = 2:max_mtry_cls)

set.seed(123)
rf_cls_model <- train(
  Activity.Level ~ .,
  data = train_cls,
  method = "rf",
  trControl = ctrl_cls,
  tuneGrid = rf_cls_grid,
  ntree = 300,
  importance = TRUE
)

cat("\n--- RANDOM FOREST CLASSIFICATION TUNING ---\n")
print(rf_cls_model)
rf_cls_preds <- predict(rf_cls_model, newdata = test_cls)

# 6. Save Models & Predictions
saveRDS(dt_model, here("outputs", "model_results", "dt_classification_model.rds"))
saveRDS(rf_cls_model, here("outputs", "model_results", "rf_classification_model.rds"))

cls_predictions <- data.frame(
  Actual_Activity = test_cls$Activity.Level,
  DT_Predicted    = dt_preds,
  RF_Predicted    = rf_cls_preds
)
write_csv(cls_predictions, here("outputs", "tables", "08_classification_predictions.csv"))
cat("\n08_classification.R completed successfully!\n")