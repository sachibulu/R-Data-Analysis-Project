#member4-clustering

library(ggplot2)
library(cluster)
library(factoextra)


cleaned_data <- read.csv("data/processed/smartwatch_features.csv")

head(cleaned_data)
str(cleaned_data)


# select clustering variables

#column positions follow the cleaned dataset:2 heart rate, 3 blood oxygen, 4 step count, 5 sleep duration,6 activity level, 7 stress level
cluster_data <- data.frame(
  User_ID        = cleaned_data[[1]],
  Heart_Rate     = cleaned_data[[2]],
  Blood_Oxygen   = cleaned_data[[3]],
  Step_Count     = cleaned_data[[4]],
  Sleep_Duration = cleaned_data[[5]],
  Stress_Level   = suppressWarnings(as.numeric(cleaned_data[[7]])),
  Activity_Level = cleaned_data[[6]]
)

#stress "Very High" is not a number so it becomes NA here
#activity "Nan" is a leftover missing label so it becomes NA too
cluster_data$Activity_Level[
  cluster_data$Activity_Level %in% c("Nan", "NaN", "NA", "")
] <- NA


summary(cluster_data)


#handle impossible values and missing values

#count impossible values before changing them
invalid_heart_rate <- sum(cluster_data$Heart_Rate > 220, na.rm = TRUE)
invalid_sleep      <- sum(cluster_data$Sleep_Duration < 0 |
                            cluster_data$Sleep_Duration > 24, na.rm = TRUE)
invalid_stress     <- sum(is.na(cluster_data$Stress_Level) &
                            !is.na(cleaned_data[[7]]))

#heart rate above 220 and negative sleep are not possible
cluster_data$Heart_Rate[cluster_data$Heart_Rate > 220] <- NA
cluster_data$Sleep_Duration[
  cluster_data$Sleep_Duration < 0 | cluster_data$Sleep_Duration > 24
] <- NA

#k-means cannot use missing values so complete rows are kept
clustering_variables <- c("Heart_Rate", "Blood_Oxygen", "Step_Count",
                          "Sleep_Duration", "Stress_Level")

rows_before <- nrow(cluster_data)
cluster_data <- cluster_data[complete.cases(cluster_data[, clustering_variables]), ]
rows_after <- nrow(cluster_data)

#step count has a few extremely large values, they are capped at the 99th percentile so they do not dominate the distance
step_cap <- quantile(cluster_data$Step_Count, 0.99)
cluster_data$Step_Count_Capped <- pmin(cluster_data$Step_Count, step_cap)

#preparation summary
preparation_summary <- data.frame(
  Step = c("Rows before filtering",
           "Heart rate above 220 set to missing",
           "Sleep duration below 0 or above 24 set to missing",
           "Stress level not numeric (e.g. Very High) set to missing",
           "Rows removed (missing values in clustering variables)",
           "Rows used for clustering",
           "Step count cap (99th percentile)"),
  Value = c(rows_before,
            invalid_heart_rate,
            invalid_sleep,
            invalid_stress,
            rows_before - rows_after,
            rows_after,
            round(step_cap, 2))
)
print(preparation_summary)

write.csv(preparation_summary,
          "outputs/tables/clustering_preparation_summary.csv",
          row.names = FALSE)


#scale variables
scaled_data <- scale(cluster_data[, c("Heart_Rate", "Blood_Oxygen",
                                      "Step_Count_Capped",
                                      "Sleep_Duration", "Stress_Level")])

summary(scaled_data)


#choose the number of clusters

set.seed(123)

#silhouette is calculated on a random sample of 2000 rows to keep it fast
sample_rows <- sample(nrow(scaled_data), 2000)
sample_distance <- dist(scaled_data[sample_rows, ])

k_values <- 2:8
total_within_ss <- numeric(length(k_values))
average_silhouette <- numeric(length(k_values))
kmeans_models <- list()

for (i in seq_along(k_values)) {
  k <- k_values[i]
  kmeans_models[[i]] <- kmeans(scaled_data, centers = k, nstart = 25, iter.max = 50)
  total_within_ss[i] <- kmeans_models[[i]]$tot.withinss
  silhouette_result <- silhouette(kmeans_models[[i]]$cluster[sample_rows],
                                  sample_distance)
  average_silhouette[i] <- mean(silhouette_result[, 3])
}

k_selection <- data.frame(
  K = k_values,
  Total_Within_SS = round(total_within_ss, 2),
  Average_Silhouette = round(average_silhouette, 4)
)
print(k_selection)

write.csv(k_selection,
          "outputs/tables/kmeans_k_selection.csv",
          row.names = FALSE)

#elbow plot
elbow_plot <- ggplot(k_selection, aes(x = K, y = Total_Within_SS)) +
  geom_line(color = "blue") +
  geom_point(size = 3, color = "blue") +
  scale_x_continuous(breaks = k_values) +
  labs(title = "Elbow Method for Choosing k",
       x = "Number of Clusters (k)",
       y = "Total Within-Cluster Sum of Squares") +
  theme_minimal()

print(elbow_plot)
ggsave("outputs/plots/kmeans_elbow_plot.png",
       plot = elbow_plot, width = 8, height = 6)

#silhouette plot
silhouette_plot <- ggplot(k_selection, aes(x = K, y = Average_Silhouette)) +
  geom_line(color = "lightgreen") +
  geom_point(size = 3, color = "lightgreen") +
  scale_x_continuous(breaks = k_values) +
  labs(title = "Average Silhouette Width for Choosing k",
       x = "Number of Clusters (k)",
       y = "Average Silhouette Width") +
  theme_minimal()

print(silhouette_plot)
ggsave("outputs/plots/kmeans_silhouette_plot.png",
       plot = silhouette_plot, width = 8, height = 6)

#the k with the highest average silhouette width is selected
best_index <- which.max(k_selection$Average_Silhouette)
best_k <- k_selection$K[best_index]
best_k


# final k-means model

final_model <- kmeans_models[[best_index]]
cluster_data$Cluster <- factor(final_model$cluster)

#cluster sizes
cluster_sizes <- data.frame(
  Cluster = levels(cluster_data$Cluster),
  Observations = as.numeric(table(cluster_data$Cluster)),
  Percentage = round(as.numeric(prop.table(table(cluster_data$Cluster))) * 100, 2)
)
print(cluster_sizes)

write.csv(cluster_sizes,
          "outputs/tables/cluster_sizes.csv",
          row.names = FALSE)

#final model quality
final_silhouette <- silhouette(final_model$cluster[sample_rows],
                               sample_distance)
silhouette_by_cluster <- data.frame(
  Cluster = levels(cluster_data$Cluster),
  Average_Silhouette = round(as.numeric(
    tapply(final_silhouette[, 3], final_silhouette[, 1], mean)), 4)
)
print(silhouette_by_cluster)

model_summary <- data.frame(
  Metric = c("Selected k",
             "Observations used",
             "Total within-cluster SS",
             "Between-cluster SS",
             "Between SS / Total SS (%)",
             "Average silhouette width (sample of 2000)"),
  Value = c(best_k,
            nrow(scaled_data),
            round(final_model$tot.withinss, 2),
            round(final_model$betweenss, 2),
            round(final_model$betweenss / final_model$totss * 100, 2),
            round(mean(final_silhouette[, 3]), 4))
)
print(model_summary)

write.csv(model_summary,
          "outputs/model_results/kmeans_model_summary.csv",
          row.names = FALSE)

saveRDS(final_model, "outputs/model_results/kmeans_model.rds")


#cluster profiles

#average of each variable in original units
cluster_profile <- aggregate(
  cluster_data[, c("Heart_Rate", "Blood_Oxygen", "Step_Count",
                   "Sleep_Duration", "Stress_Level")],
  by = list(Cluster = cluster_data$Cluster),
  FUN = mean
)
cluster_profile[, -1] <- round(cluster_profile[, -1], 2)
print(cluster_profile)

write.csv(cluster_profile,
          "outputs/tables/cluster_profiles.csv",
          row.names = FALSE)

#cluster centres in standardised units
cluster_centres_scaled <- data.frame(
  Cluster = levels(cluster_data$Cluster),
  round(final_model$centers, 3)
)
print(cluster_centres_scaled)

write.csv(cluster_centres_scaled,
          "outputs/tables/cluster_centres_scaled.csv",
          row.names = FALSE)

#profile plot using standardised centres
centre_names <- c("Heart Rate", "Blood Oxygen", "Step Count",
                  "Sleep Duration", "Stress Level")

centre_plot_data <- data.frame(
  Cluster = rep(levels(cluster_data$Cluster), times = length(centre_names)),
  Variable = rep(centre_names, each = nrow(final_model$centers)),
  Centre = as.vector(final_model$centers)
)

profile_plot <- ggplot(centre_plot_data,
                       aes(x = Variable, y = Centre, fill = Cluster)) +
  geom_col(position = "dodge", color = "black") +
  geom_hline(yintercept = 0) +
  labs(title = "Cluster Profiles (Standardised Centres)",
       x = "Variable",
       y = "Standardised Mean (0 = overall average)") +
  theme_minimal()

print(profile_plot)
ggsave("outputs/plots/cluster_profile_plot.png",
       plot = profile_plot, width = 10, height = 6)

#cluster visualisation on the first two principal components
cluster_plot <- fviz_cluster(
  final_model,
  data = scaled_data,
  geom = "point",
  alpha = 0.4,
  ellipse.type = "convex",
  ggtheme = theme_minimal()
) +
  labs(title = "K-means Clusters (Principal Components)")

print(cluster_plot)
ggsave("outputs/plots/kmeans_cluster_plot.png",
       plot = cluster_plot, width = 8, height = 6)



#compare clusters with activity level

#activity level was not used to build the clusters
#rows with missing activity level are left out of this comparison
activity_data <- cluster_data[!is.na(cluster_data$Activity_Level), ]

activity_table <- table(activity_data$Cluster, activity_data$Activity_Level)
print(activity_table)

activity_percentage <- round(prop.table(activity_table, margin = 1) * 100, 2)
print(activity_percentage)

write.csv(as.data.frame(activity_table),
          "outputs/tables/cluster_activity_counts.csv",
          row.names = FALSE)

activity_plot_data <- as.data.frame(activity_percentage)
names(activity_plot_data) <- c("Cluster", "Activity_Level", "Percentage")

activity_plot <- ggplot(activity_plot_data,
                        aes(x = Cluster, y = Percentage, fill = Activity_Level)) +
  geom_col(color = "black") +
  labs(title = "Activity Level within Each Cluster",
       x = "Cluster",
       y = "Percentage of Cluster",
       fill = "Activity Level") +
  theme_minimal()

print(activity_plot)
ggsave("outputs/plots/cluster_activity_plot.png",
       plot = activity_plot, width = 8, height = 6)

#chi-square test between cluster and activity level
activity_test <- chisq.test(activity_table)
print(activity_test)



#export clustered dataset

#step count capped column is only needed for scaling
cluster_data$Step_Count_Capped <- NULL

write.csv(cluster_data,
          "data/processed/smartwatch_clustered.csv",
          row.names = FALSE)


head(cluster_data)
table(cluster_data$Cluster)
