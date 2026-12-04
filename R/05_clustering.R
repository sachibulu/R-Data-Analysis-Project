
# PROJECT: Smartwatch Health Analytics
# SCRIPT: Clustering Analysis
# PURPOSE: Prepare data, perform K-means clustering, evaluate clusters,
#          generate cluster profiles and compare clusters with activity levels

# 1. Load required libraries

library(ggplot2)
library(cluster)
library(factoextra)

# 2. Load the engineered dataset

cleaned_data <- read.csv(
  "data/processed/smartwatch_features.csv",
  stringsAsFactors = FALSE
)

cat("\nCLUSTERING DATASET INFORMATION\n")

print(dim(cleaned_data))
print(str(cleaned_data))

# 3. Select clustering variables

cluster_data <- data.frame(
  User_ID = cleaned_data[[1]],
  Heart_Rate = cleaned_data[[2]],
  Blood_Oxygen = cleaned_data[[3]],
  Step_Count = cleaned_data[[4]],
  Sleep_Duration = cleaned_data[[5]],
  Stress_Level = suppressWarnings(as.numeric(cleaned_data[[7]])),
  Activity_Level = trimws(cleaned_data[[6]])
)

# Activity Level missing values were already standardised
# during the data cleaning stage

cluster_data$Activity_Level[
  cluster_data$Activity_Level %in% c("Nan", "NaN", "NA", "")
] <- NA

# "Very High" cannot be converted to the numeric 1-10 scale
# without evidence that it represents a particular numeric value

summary(cluster_data)

# 4. Identify invalid and non-numeric values

invalid_heart_rate <- sum(
  cluster_data$Heart_Rate > 220,
  na.rm = TRUE
)

invalid_sleep <- sum(
  cluster_data$Sleep_Duration < 0 |
    cluster_data$Sleep_Duration > 24,
  na.rm = TRUE
)

invalid_stress <- sum(
  is.na(cluster_data$Stress_Level) &
    !is.na(cleaned_data[[7]])
)

# 5. Handle implausible values

# Heart rates above 220 BPM are excluded from this analysis
# as potentially implausible observations

cluster_data$Heart_Rate[
  cluster_data$Heart_Rate > 220
] <- NA

# Sleep durations outside 0-24 hours are excluded

cluster_data$Sleep_Duration[
  cluster_data$Sleep_Duration < 0 |
    cluster_data$Sleep_Duration > 24
] <- NA

# 6. Handle missing values for K-means

# Activity Level and User ID are not used to build the clusters

clustering_variables <- c(
  "Heart_Rate",
  "Blood_Oxygen",
  "Step_Count",
  "Sleep_Duration",
  "Stress_Level"
)

rows_before <- nrow(cluster_data)

cluster_data <- cluster_data[
  complete.cases(cluster_data[, clustering_variables]),
]

rows_after <- nrow(cluster_data)

if (rows_after < 8) {
  stop("Insufficient complete observations for K-means clustering.")
}

# 7. Cap extreme step counts

# The 99th percentile is used to reduce the influence
# of extremely large step counts during clustering

step_cap <- as.numeric(
  quantile(cluster_data$Step_Count, 0.99)
)

cluster_data$Step_Count_Capped <- pmin(
  cluster_data$Step_Count,
  step_cap
)

# 8. Create preparation summary

preparation_summary <- data.frame(
  Step = c(
    "Rows before filtering",
    "Heart rates above 220 BPM treated as implausible",
    "Sleep durations outside 0-24 hours treated as invalid",
    "Non-numeric stress values excluded",
    "Rows removed due to missing clustering variables",
    "Rows retained for clustering",
    "Step count cap (99th percentile)"
  ),
  
  Value = c(
    rows_before,
    invalid_heart_rate,
    invalid_sleep,
    invalid_stress,
    rows_before - rows_after,
    rows_after,
    round(step_cap, 2)
  )
)

cat("\nCLUSTERING PREPARATION SUMMARY\n")
print(preparation_summary)

write.csv(
  preparation_summary,
  "outputs/tables/clustering_preparation_summary.csv",
  row.names = FALSE
)

# 9. Scale clustering variables

scaled_data <- scale(
  cluster_data[, c(
    "Heart_Rate",
    "Blood_Oxygen",
    "Step_Count_Capped",
    "Sleep_Duration",
    "Stress_Level"
  )]
)

if (any(!is.finite(scaled_data))) {
  stop("Non-finite values detected after scaling.")
}

cat("\nSCALED DATA SUMMARY\n")
print(summary(scaled_data))

# 10. Determine the number of clusters

set.seed(123)

# Use a sample of up to 2,000 observations for silhouette analysis

sample_size <- min(2000, nrow(scaled_data))

sample_rows <- sample(
  seq_len(nrow(scaled_data)),
  sample_size
)

sample_distance <- dist(
  scaled_data[sample_rows, ]
)

# Evaluate cluster counts from 2 to 8

k_values <- 2:min(8, nrow(scaled_data) - 1)

total_within_ss <- numeric(length(k_values))
average_silhouette <- numeric(length(k_values))

kmeans_models <- list()

for (i in seq_along(k_values)) {
  
  k <- k_values[i]
  
  kmeans_models[[i]] <- kmeans(
    scaled_data,
    centers = k,
    nstart = 25,
    iter.max = 50
  )
  
  total_within_ss[i] <- kmeans_models[[i]]$tot.withinss
  
  silhouette_result <- silhouette(
    kmeans_models[[i]]$cluster[sample_rows],
    sample_distance
  )
  
  average_silhouette[i] <- mean(
    silhouette_result[, 3]
  )
}

# 11. Compare cluster selection results

k_selection <- data.frame(
  K = k_values,
  Total_Within_SS = round(total_within_ss, 2),
  Average_Silhouette = round(average_silhouette, 4)
)

cat("\nK-MEANS CLUSTER SELECTION RESULTS\n")
print(k_selection)

write.csv(
  k_selection,
  "outputs/tables/kmeans_k_selection.csv",
  row.names = FALSE
)

# 12. Generate elbow plot

elbow_plot <- ggplot(
  k_selection,
  aes(x = K, y = Total_Within_SS)
) +
  geom_line(color = "blue") +
  geom_point(size = 3, color = "blue") +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "Elbow Method for Choosing k",
    x = "Number of Clusters (k)",
    y = "Total Within-Cluster Sum of Squares"
  ) +
  theme_minimal()

print(elbow_plot)

ggsave(
  "outputs/plots/kmeans_elbow_plot.png",
  plot = elbow_plot,
  width = 8,
  height = 6
)

# 13. Generate silhouette plot

silhouette_plot <- ggplot(
  k_selection,
  aes(x = K, y = Average_Silhouette)
) +
  geom_line(color = "lightgreen") +
  geom_point(size = 3, color = "lightgreen") +
  scale_x_continuous(breaks = k_values) +
  labs(
    title = "Average Silhouette Width for Choosing k",
    x = "Number of Clusters (k)",
    y = "Average Silhouette Width"
  ) +
  theme_minimal()

print(silhouette_plot)

ggsave(
  "outputs/plots/kmeans_silhouette_plot.png",
  plot = silhouette_plot,
  width = 8,
  height = 6
)

# 14. Select the best number of clusters

# The highest average silhouette width is used as the
# primary selection criterion

best_index <- which.max(
  k_selection$Average_Silhouette
)

best_k <- k_selection$K[best_index]

cat("\nSELECTED NUMBER OF CLUSTERS:\n")
print(best_k)

# 15. Build the final K-means model

final_model <- kmeans_models[[best_index]]

cluster_data$Cluster <- factor(
  final_model$cluster
)

# 16. Calculate cluster sizes

cluster_sizes <- data.frame(
  Cluster = names(table(cluster_data$Cluster)),
  Observations = as.numeric(table(cluster_data$Cluster)),
  Percentage = round(
    as.numeric(prop.table(table(cluster_data$Cluster))) * 100,
    2
  )
)

cat("\nCLUSTER SIZES\n")
print(cluster_sizes)

write.csv(
  cluster_sizes,
  "outputs/tables/cluster_sizes.csv",
  row.names = FALSE
)

# 17. Evaluate final clustering quality

final_silhouette <- silhouette(
  final_model$cluster[sample_rows],
  sample_distance
)

silhouette_by_cluster <- data.frame(
  Cluster = as.character(sort(unique(final_model$cluster))),
  Average_Silhouette = round(
    as.numeric(
      tapply(
        final_silhouette[, 3],
        final_silhouette[, 1],
        mean
      )
    ),
    4
  )
)

cat("\nSILHOUETTE SCORE BY CLUSTER\n")
print(silhouette_by_cluster)

model_summary <- data.frame(
  Metric = c(
    "Selected k",
    "Observations used",
    "Total within-cluster SS",
    "Between-cluster SS",
    "Between SS / Total SS (%)",
    "Average silhouette width (sample)"
  ),
  
  Value = c(
    best_k,
    nrow(scaled_data),
    round(final_model$tot.withinss, 2),
    round(final_model$betweenss, 2),
    round(
      final_model$betweenss / final_model$totss * 100,
      2
    ),
    round(mean(final_silhouette[, 3]), 4)
  )
)

cat("\nFINAL K-MEANS MODEL SUMMARY\n")
print(model_summary)

write.csv(
  model_summary,
  "outputs/model_results/kmeans_model_summary.csv",
  row.names = FALSE
)

write.csv(
  silhouette_by_cluster,
  "outputs/tables/cluster_silhouette_scores.csv",
  row.names = FALSE
)

saveRDS(
  final_model,
  "outputs/model_results/kmeans_model.rds"
)

# 18. Generate cluster profiles in original units

cluster_profile <- aggregate(
  cluster_data[, c(
    "Heart_Rate",
    "Blood_Oxygen",
    "Step_Count",
    "Sleep_Duration",
    "Stress_Level"
  )],
  by = list(Cluster = cluster_data$Cluster),
  FUN = mean
)

cluster_profile[, -1] <- round(
  cluster_profile[, -1],
  2
)

cat("\nCLUSTER PROFILES\n")
print(cluster_profile)

write.csv(
  cluster_profile,
  "outputs/tables/cluster_profiles.csv",
  row.names = FALSE
)

# 19. Generate standardised cluster centres

cluster_centres_scaled <- data.frame(
  Cluster = rownames(final_model$centers),
  round(final_model$centers, 3),
  row.names = NULL
)

cat("\nSTANDARDISED CLUSTER CENTRES\n")
print(cluster_centres_scaled)

write.csv(
  cluster_centres_scaled,
  "outputs/tables/cluster_centres_scaled.csv",
  row.names = FALSE
)

# 20. Visualise cluster profiles

centre_names <- c(
  "Heart Rate",
  "Blood Oxygen",
  "Step Count",
  "Sleep Duration",
  "Stress Level"
)

centre_plot_data <- data.frame(
  Cluster = rep(
    rownames(final_model$centers),
    times = length(centre_names)
  ),
  
  Variable = rep(
    centre_names,
    each = nrow(final_model$centers)
  ),
  
  Centre = as.vector(final_model$centers)
)

profile_plot <- ggplot(
  centre_plot_data,
  aes(x = Variable, y = Centre, fill = Cluster)
) +
  geom_col(
    position = "dodge",
    color = "black"
  ) +
  geom_hline(yintercept = 0) +
  labs(
    title = "Cluster Profiles (Standardised Centres)",
    x = "Variable",
    y = "Standardised Mean (0 = Overall Average)"
  ) +
  theme_minimal()

print(profile_plot)

ggsave(
  "outputs/plots/cluster_profile_plot.png",
  plot = profile_plot,
  width = 10,
  height = 6
)

# 21. Visualise clusters using principal components

cluster_plot <- fviz_cluster(
  final_model,
  data = scaled_data,
  geom = "point",
  alpha = 0.4,
  ellipse.type = "convex",
  ggtheme = theme_minimal()
) +
  labs(
    title = "K-means Clusters (Principal Components)"
  )

print(cluster_plot)

ggsave(
  "outputs/plots/kmeans_cluster_plot.png",
  plot = cluster_plot,
  width = 8,
  height = 6
)

# 22. Compare clusters with activity levels

# Activity Level was not used to construct the clusters.
# Missing activity values are excluded only from this comparison.

activity_data <- cluster_data[
  !is.na(cluster_data$Activity_Level),
]

activity_table <- table(
  activity_data$Cluster,
  activity_data$Activity_Level
)

cat("\nCLUSTER AND ACTIVITY LEVEL COUNTS\n")
print(activity_table)

activity_percentage <- round(
  prop.table(activity_table, margin = 1) * 100,
  2
)

cat("\nACTIVITY LEVEL PERCENTAGES WITHIN EACH CLUSTER\n")
print(activity_percentage)

write.csv(
  as.data.frame(activity_table),
  "outputs/tables/cluster_activity_counts.csv",
  row.names = FALSE
)

activity_plot_data <- as.data.frame(
  activity_percentage
)

names(activity_plot_data) <- c(
  "Cluster",
  "Activity_Level",
  "Percentage"
)

activity_plot <- ggplot(
  activity_plot_data,
  aes(
    x = Cluster,
    y = Percentage,
    fill = Activity_Level
  )
) +
  geom_col(color = "black") +
  labs(
    title = "Activity Level within Each Cluster",
    x = "Cluster",
    y = "Percentage of Cluster",
    fill = "Activity Level"
  ) +
  theme_minimal()

print(activity_plot)

ggsave(
  "outputs/plots/cluster_activity_plot.png",
  plot = activity_plot,
  width = 8,
  height = 6
)

# 23. Test association between clusters and activity levels

if (nrow(activity_table) > 1 && ncol(activity_table) > 1) {
  
  activity_test <- chisq.test(activity_table)
  
  cat("\nCHI-SQUARE TEST: CLUSTER VS ACTIVITY LEVEL\n")
  print(activity_test)
  
  cat("\nEXPECTED CELL COUNTS\n")
  print(activity_test$expected)
  
  if (any(activity_test$expected < 5)) {
    cat(
      "\nWARNING: Some expected cell counts are below 5.",
      "Interpret the chi-square test with caution.\n"
    )
  }
  
} else {
  
  cat(
    "\nChi-square test skipped because there are",
    "insufficient activity categories or clusters.\n"
  )
}

# 24. Export the clustered dataset

# The capped step count is only needed for clustering.
# The original Step_Count variable is retained in the export.

cluster_data$Step_Count_Capped <- NULL

write.csv(
  cluster_data,
  "data/processed/smartwatch_clustered.csv",
  row.names = FALSE
)

cat("\nFINAL CLUSTERED DATASET DIMENSIONS\n")
print(dim(cluster_data))

cat("\nFINAL CLUSTER DISTRIBUTION\n")
print(table(cluster_data$Cluster))

cat("\nCLUSTERING ANALYSIS COMPLETED SUCCESSFULLY\n")