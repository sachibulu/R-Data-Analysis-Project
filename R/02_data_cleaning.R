
# PROJECT: Smartwatch Health Analytics
# SCRIPT: Data Cleaning
# PURPOSE: Investigate data quality, clean inconsistencies,
#          identify outliers, handle missing values and export results

# 1. Load required libraries

library(tidyverse)
library(here)
library(skimr)
library(naniar)


# 2. Load the original dataset

raw_data <- read_csv(
  here("data", "raw", "smartwatch_uncleaned.csv"),
  show_col_types = FALSE
)


# 3. Initial dataset investigation

dim(raw_data)
names(raw_data)
str(raw_data)
summary(raw_data)
skim(raw_data)


# 4. Investigate missing values before cleaning

missing_summary <- data.frame(
  Variable = names(raw_data),
  
  Missing_Count = colSums(is.na(raw_data)),
  
  Missing_Percentage = round(
    colMeans(is.na(raw_data)) * 100, 2
  )
)

print(missing_summary)

write_csv(
  missing_summary,
  here("outputs", "tables", "missing_values_before.csv")
)


# Visualise missing values

missing_plot <- vis_miss(raw_data)

ggsave(
  here("outputs", "plots", "missing_values_before.png"),
  plot = missing_plot,
  width = 10,
  height = 6
)


# 5. Investigate incorrect values


# SLEEP DURATION INVESTIGATION

# Display unique sleep duration values

unique(raw_data$`Sleep Duration (hours)`)


# Store sleep duration values

sleep_values <- raw_data$`Sleep Duration (hours)`


# Identify invalid non-numeric values

sleep_invalid <- sleep_values[
  !is.na(sleep_values) &
    is.na(suppressWarnings(as.numeric(sleep_values)))
]


# Display invalid values

unique(sleep_invalid)


# Count invalid entries

length(sleep_invalid)


# Create a working copy

cleaned_data <- raw_data


# Convert Sleep Duration to numeric

cleaned_data <- cleaned_data %>%
  mutate(
    `Sleep Duration (hours)` =
      suppressWarnings(
        as.numeric(`Sleep Duration (hours)`)
      )
  )


# Investigate negative sleep durations

negative_sleep_count <- sum(
  cleaned_data$`Sleep Duration (hours)` < 0,
  na.rm = TRUE
)

cat(
  "\nNegative Sleep Duration values:",
  negative_sleep_count,
  "\n"
)


# Convert negative sleep durations into missing values

cleaned_data <- cleaned_data %>%
  mutate(
    `Sleep Duration (hours)` = if_else(
      !is.na(`Sleep Duration (hours)`) &
        `Sleep Duration (hours)` < 0,
      NA_real_,
      `Sleep Duration (hours)`
    )
  )


# Display updated sleep duration summary

summary(cleaned_data$`Sleep Duration (hours)`)

range(
  cleaned_data$`Sleep Duration (hours)`,
  na.rm = TRUE
)


# ACTIVITY LEVEL INVESTIGATION

# Display unique activity categories

unique(raw_data$`Activity Level`)


# Count each original category

raw_data %>%
  count(`Activity Level`, sort = TRUE)


# Standardise activity categories and handle missing values

cleaned_data <- cleaned_data %>%
  mutate(
    
    # Convert values to lowercase and remove surrounding spaces
    
    `Activity Level` = str_to_lower(
      str_trim(as.character(`Activity Level`))
    ),
    
    # Convert missing-value tokens into proper NA values
    
    `Activity Level` = na_if(`Activity Level`, "nan"),
    
    `Activity Level` = na_if(`Activity Level`, ""),
    
    # Standardise category formatting
    
    `Activity Level` = str_replace_all(
      `Activity Level`, "_", " "
    ),
    
    # Correct spelling inconsistencies
    
    `Activity Level` = case_when(
      
      `Activity Level` %in%
        c("seddentary", "sedentary") ~ "Sedentary",
      
      `Activity Level` %in%
        c("actve", "active") ~ "Active",
      
      `Activity Level` == "highly active" ~ "Highly Active",
      
      TRUE ~ str_to_title(`Activity Level`)
    )
  )


# Display cleaned activity categories

cleaned_data %>%
  count(`Activity Level`, sort = TRUE)


# Create activity level summary

activity_level_summary <- cleaned_data %>%
  count(`Activity Level`, name = "Frequency")


# Export activity level summary

write_csv(
  activity_level_summary,
  here("outputs", "tables", "activity_level_summary.csv")
)


# STRESS LEVEL INVESTIGATION

# Display unique original stress values

unique(raw_data$`Stress Level`)


# Count original stress categories

raw_data %>%
  count(`Stress Level`, sort = TRUE)


# Clean stress level formatting and missing values

cleaned_data <- cleaned_data %>%
  mutate(
    
    # Convert values to character and remove surrounding spaces
    
    `Stress Level` = str_trim(
      as.character(`Stress Level`)
    ),
    
    # Convert blank values into proper NA values
    
    `Stress Level` = na_if(`Stress Level`, "")
  )


# Preserve numeric stress categories and Very High

# Create stress level summary

stress_level_summary <- cleaned_data %>%
  count(`Stress Level`, name = "Frequency")


# Export stress level summary

write_csv(
  stress_level_summary,
  here("outputs", "tables", "stress_level_summary.csv")
)


# 6. Identify duplicate records


# Count exact duplicate rows in original dataset

duplicates_before <- sum(duplicated(raw_data))

print(duplicates_before)


# Count occurrences of each User ID

raw_data %>%
  count(`User ID`, sort = TRUE)


# Count exact duplicates in cleaned dataset

duplicates_after <- sum(duplicated(cleaned_data))

print(duplicates_after)


# 7. Outlier investigation


# HEART RATE

# Statistical summary

summary(cleaned_data$`Heart Rate (BPM)`)


# Create boxplot

heart_rate_plot <- ggplot(
  cleaned_data,
  aes(y = `Heart Rate (BPM)`)
) +
  geom_boxplot() +
  labs(
    title = "Heart Rate Outlier Investigation",
    y = "Heart Rate (BPM)"
  ) +
  theme_minimal()


# Display plot

print(heart_rate_plot)


# Save plot

ggsave(
  here("outputs", "plots", "heart_rate_boxplot.png"),
  plot = heart_rate_plot,
  width = 8,
  height = 6
)


# BLOOD OXYGEN LEVEL

summary(cleaned_data$`Blood Oxygen Level (%)`)

blood_oxygen_plot <- ggplot(
  cleaned_data,
  aes(y = `Blood Oxygen Level (%)`)
) +
  geom_boxplot() +
  labs(
    title = "Blood Oxygen Outlier Investigation",
    y = "Blood Oxygen Level (%)"
  ) +
  theme_minimal()

print(blood_oxygen_plot)

ggsave(
  here("outputs", "plots", "blood_oxygen_boxplot.png"),
  plot = blood_oxygen_plot,
  width = 8,
  height = 6
)


# STEP COUNT

summary(cleaned_data$`Step Count`)

step_count_plot <- ggplot(
  cleaned_data,
  aes(y = `Step Count`)
) +
  geom_boxplot() +
  labs(
    title = "Step Count Outlier Investigation",
    y = "Step Count"
  ) +
  theme_minimal()

print(step_count_plot)

ggsave(
  here("outputs", "plots", "step_count_boxplot.png"),
  plot = step_count_plot,
  width = 8,
  height = 6
)


# SLEEP DURATION

summary(cleaned_data$`Sleep Duration (hours)`)

sleep_duration_plot <- ggplot(
  cleaned_data,
  aes(y = `Sleep Duration (hours)`)
) +
  geom_boxplot() +
  labs(
    title = "Sleep Duration Outlier Investigation",
    y = "Sleep Duration (hours)"
  ) +
  theme_minimal()

print(sleep_duration_plot)

ggsave(
  here("outputs", "plots", "sleep_duration_boxplot.png"),
  plot = sleep_duration_plot,
  width = 8,
  height = 6
)


# 8. IQR OUTLIER IDENTIFICATION FUNCTION

identify_outliers <- function(data, variable_name) {
  
  values <- data[[variable_name]]
  
  Q1 <- quantile(values, 0.25, na.rm = TRUE)
  
  Q3 <- quantile(values, 0.75, na.rm = TRUE)
  
  IQR_value <- IQR(values, na.rm = TRUE)
  
  lower_limit <- Q1 - 1.5 * IQR_value
  
  upper_limit <- Q3 + 1.5 * IQR_value
  
  outliers <- data %>%
    filter(
      .data[[variable_name]] < lower_limit |
        .data[[variable_name]] > upper_limit
    ) %>%
    mutate(
      Variable = variable_name,
      Lower_Limit = as.numeric(lower_limit),
      Upper_Limit = as.numeric(upper_limit)
    )
  
  return(outliers)
}


# Identify outliers in each numerical variable

heart_rate_outliers <- identify_outliers(
  cleaned_data, "Heart Rate (BPM)"
)

blood_oxygen_outliers <- identify_outliers(
  cleaned_data, "Blood Oxygen Level (%)"
)

step_count_outliers <- identify_outliers(
  cleaned_data, "Step Count"
)

sleep_duration_outliers <- identify_outliers(
  cleaned_data, "Sleep Duration (hours)"
)


# Combine all potential outliers

potential_outliers <- bind_rows(
  heart_rate_outliers,
  blood_oxygen_outliers,
  step_count_outliers,
  sleep_duration_outliers
)


# Export potential outliers

write_csv(
  potential_outliers,
  here("outputs", "tables", "potential_outliers.csv")
)


# 9. MISSING VALUE HANDLING DECISIONS

cleaning_decisions <- data.frame(
  
  Variable = c(
    "User ID",
    "Heart Rate (BPM)",
    "Blood Oxygen Level (%)",
    "Step Count",
    "Sleep Duration (hours)",
    "Activity Level",
    "Stress Level"
  ),
  
  Problem = c(
    "Missing identifiers",
    "Missing measurements",
    "Missing measurements",
    "Missing measurements",
    "Missing, invalid text and negative values",
    "Missing values and inconsistent spelling",
    "Missing values and mixed representations"
  ),
  
  Proposed_Action = c(
    "Investigate suitability for user-level analysis",
    "Median imputation",
    "Retain missing values for separate evaluation",
    "Retain missing values for separate evaluation",
    "Convert invalid text and negative values to NA",
    "Convert missing tokens to NA and standardise categories",
    "Convert blanks to NA and preserve original categories"
  )
)


# Display cleaning decisions

print(cleaning_decisions)


# 10. MEDIAN IMPUTATION FOR HEART RATE

heart_rate_median <- median(
  cleaned_data$`Heart Rate (BPM)`,
  na.rm = TRUE
)


# Replace missing Heart Rate values with the median

cleaned_data$`Heart Rate (BPM)`[
  is.na(cleaned_data$`Heart Rate (BPM)`)
] <- heart_rate_median


# 11. FINAL CLEANED DATASET


# Check dimensions

dim(cleaned_data)


# Check structure

str(cleaned_data)


# Check summary

summary(cleaned_data)


# Check missing values

colSums(is.na(cleaned_data))


# Check duplicate records

sum(duplicated(cleaned_data))


# Export final cleaned dataset

write_csv(
  cleaned_data,
  here("data", "processed", "smartwatch_cleaned.csv")
)


# 12. VERIFY CLEANED CATEGORICAL VARIABLES


# Check Activity Level

cat("\nCLEANED ACTIVITY LEVEL FREQUENCIES:\n")

cleaned_data %>%
  count(`Activity Level`)


# Check Stress Level

cat("\nCLEANED STRESS LEVEL FREQUENCIES:\n")

cleaned_data %>%
  count(`Stress Level`)


# 13. MISSING VALUES AFTER CLEANING


missing_after <- data.frame(
  
  Variable = names(cleaned_data),
  
  Missing_Count = colSums(is.na(cleaned_data)),
  
  Missing_Percentage = round(
    colMeans(is.na(cleaned_data)) * 100, 2
  )
)


# Display missing values after cleaning

print(missing_after)


# Export missing values summary

write_csv(
  missing_after,
  here("outputs", "tables", "missing_values_after.csv")
)


# Export updated activity level summary

activity_level_summary <- cleaned_data %>%
  count(`Activity Level`, name = "Frequency")

write_csv(
  activity_level_summary,
  here("outputs", "tables", "activity_level_summary.csv")
)


# Export updated stress level summary

stress_level_summary <- cleaned_data %>%
  count(`Stress Level`, name = "Frequency")

write_csv(
  stress_level_summary,
  here("outputs", "tables", "stress_level_summary.csv")
)


# 14. ORIGINAL AND CLEANED DATASET DIMENSIONS


original_rows <- nrow(raw_data)

original_columns <- ncol(raw_data)

final_rows <- nrow(cleaned_data)

final_columns <- ncol(cleaned_data)


# Missing values

missing_before <- sum(is.na(raw_data))

missing_after_count <- sum(is.na(cleaned_data))


# Duplicate counts

duplicates_before <- sum(duplicated(raw_data))

duplicates_after <- sum(duplicated(cleaned_data))


# Create cleaning summary

cleaning_summary <- data.frame(
  
  Metric = c(
    "Original Rows",
    "Original Columns",
    "Missing Values Before Cleaning",
    "Missing Values After Cleaning",
    "Exact Duplicates Before Cleaning",
    "Exact Duplicates After Cleaning",
    "Potential Outlier Records Identified",
    "Final Rows",
    "Final Columns"
  ),
  
  Value = c(
    original_rows,
    original_columns,
    missing_before,
    missing_after_count,
    duplicates_before,
    duplicates_after,
    nrow(potential_outliers),
    final_rows,
    final_columns
  )
)


# Display cleaning summary

print(cleaning_summary)


# Export cleaning summary

write_csv(
  cleaning_summary,
  here("outputs", "tables", "cleaning_summary.csv")
)


# 15. WORKFLOW COMPLETION

cat("\nDATA CLEANING COMPLETED SUCCESSFULLY\n")

