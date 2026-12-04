
# PROJECT: Smartwatch Health Analytics
# SCRIPT: Main Workflow
# PURPOSE: Load packages, define paths and execute all project scripts

# 1. Load required libraries

library(tidyverse)
library(janitor)
library(skimr)
library(naniar)
library(here)

# 2. Define project paths

project_root <- here::here()

raw_data_path <- here::here(
  "data", "raw", "smartwatch_uncleaned.csv"
)

processed_data_path <- here::here(
  "data", "processed", "smartwatch_cleaned.csv"
)

# 3. Check whether the original dataset exists

if (!file.exists(raw_data_path)) {
  stop("Original dataset not found. Check the data/raw folder.")
}

# 4. Load the original dataset

raw_data <- readr::read_csv(
  raw_data_path,
  show_col_types = FALSE
)

# 5. Display basic dataset information

cat("\nSMARTWATCH HEALTH ANALYTICS PROJECT\n")

cat("Number of rows:", nrow(raw_data), "\n")
cat("Number of columns:", ncol(raw_data), "\n")

cat("\nColumn names:\n")
print(names(raw_data))

# 6. Run initial data validation

cat("\nSCRIPT 01: DATA VALIDATION\n")

source(here::here("R", "01_data_validation.R"))

validate_dataset(raw_data)

# 7. Run data cleaning

cat("\nSCRIPT 02: DATA CLEANING\n")

source(here::here("R", "02_data_cleaning.R"))

# 8. Run exploratory data analysis

cat("\nSCRIPT 03: EXPLORATORY DATA ANALYSIS\n")

source(here::here("R", "03_eda.R"))

# 9. Run feature engineering

cat("\nSCRIPT 04: FEATURE ENGINEERING\n")

source(here::here("R", "04_feature_engineering.R"))

# 10. Run clustering analysis

cat("\nSCRIPT 05: CLUSTERING ANALYSIS\n")

source(here::here("R", "05_clustering.R"))

# 11. Run association rule mining

cat("\nSCRIPT 06: ASSOCIATION RULE MINING\n")

source(here::here("R", "06_association_rules.R"))

# 12. Run regression analysis

cat("\nSCRIPT 07: REGRESSION ANALYSIS\n")

source(here::here("R", "07_regression.R"))

# 13. Run classification analysis

cat("\nSCRIPT 08: CLASSIFICATION ANALYSIS\n")

source(here::here("R", "08_classification.R"))

# 14. Run model evaluation

cat("\nSCRIPT 09: MODEL EVALUATION\n")

source(here::here("R", "09_model_evaluation.R"))

# 15. Run model comparison

cat("\nSCRIPT 10: MODEL COMPARISON\n")

source(here::here("R", "10_model_comparison.R"))

# 16. Workflow completion

cat("ALL PROJECT SCRIPTS EXECUTED SUCCESSFULLY\n")
