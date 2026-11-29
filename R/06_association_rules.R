#member4-association rule mining
#apriori algorithm on activity, sleep, stress, step count and heart rate groups


library(ggplot2)
library(arules)


cleaned_data <- read.csv("data/processed/smartwatch_features.csv")

head(cleaned_data)
str(cleaned_data)


#create categorical items

#stress level is stored as text because some rows contain "Very High"
#values that are not numbers 1 to 10 become NA
stress_number <- suppressWarnings(as.numeric(cleaned_data[[7]]))

#create stress group
#1-3 low, 4-7 medium, 8-10 high
stress_group <- cut(
  stress_number,
  breaks = c(0, 3, 7, 10),
  labels = c("Low", "Medium", "High")
)


table(stress_group, useNA = "ifany")

#activity category from feature engineering
#"Nan" is a leftover missing label so it becomes NA
activity_category <- cleaned_data$Activity_Category
activity_category[activity_category %in% c("Nan", "NaN", "NA", "")] <- NA

#sleep category from feature engineering
#negative sleep duration is not possible so it becomes NA
sleep_category <- cleaned_data$Sleep_Category
sleep_category[!is.na(cleaned_data[[5]]) & cleaned_data[[5]] < 0] <- NA

#heart rate group from feature engineering
#heart rate above 220 is not possible so it becomes NA
heart_rate_group <- cleaned_data$Heart_Rate_Group
heart_rate_group[cleaned_data[[2]] > 220] <- NA

#build item table
#each column is one item type
rule_data <- data.frame(
  Activity = activity_category,
  Sleep    = sleep_category,
  Stress   = stress_group,
  Steps    = cleaned_data$Step_Count_Group,
  HeartRate = heart_rate_group
)

#all columns must be factors for transactions
rule_data[] <- lapply(rule_data, factor)

#check item table
head(rule_data)
summary(rule_data)

#missing values are not turned into items
missing_items <- data.frame(
  Variable = names(rule_data),
  Missing_Count = colSums(is.na(rule_data)),
  Missing_Percentage = round(colMeans(is.na(rule_data)) * 100, 2)
)
print(missing_items)

write.csv(missing_items,
          "outputs/tables/rules_missing_items.csv",
          row.names = FALSE)


#create transactions

transactions <- as(rule_data, "transactions")


transactions
summary(transactions)

#item frequency
item_frequency <- sort(itemFrequency(transactions), decreasing = TRUE)

item_frequency_table <- data.frame(
  Item = names(item_frequency),
  Support = round(as.numeric(item_frequency), 4)
)
print(item_frequency_table)

write.csv(item_frequency_table,
          "outputs/tables/item_frequency.csv",
          row.names = FALSE)

#item frequency plot
item_frequency_plot <- ggplot(item_frequency_table,
                              aes(x = reorder(Item, Support), y = Support)) +
  geom_col(fill = "lightblue", color = "black") +
  coord_flip() +
  labs(title = "Item Frequency",
       x = "Item",
       y = "Support") +
  theme_minimal()

print(item_frequency_plot)
ggsave("outputs/plots/item_frequency_plot.png",
       plot = item_frequency_plot, width = 8, height = 6)



#apriori algorithm

#minimum support 2% and minimum confidence 50%
#rules have between 2 and 4 items
#the maxlen warning is expected because rules longer than 4 items are not wanted
rules <- suppressWarnings(apriori(
  transactions,
  parameter = list(
    supp = 0.02,
    conf = 0.5,
    minlen = 2,
    maxlen = 4
  )
))


length(rules)
summary(quality(rules))

#remove redundant rules
rules_sorted <- sort(rules, by = "lift")
rules_clean <- rules_sorted[!is.redundant(rules_sorted)]

length(rules_clean)


#rule tables

#convert rules to a data frame
rules_to_table <- function(rule_set) {
  
  #return an empty table if there are no rules
  if (length(rule_set) == 0) {
    return(data.frame(LHS = character(), RHS = character(),
                      Support = numeric(), Confidence = numeric(),
                      Lift = numeric(), Count = numeric()))
  }
  
  data.frame(
    LHS = labels(lhs(rule_set)),
    RHS = labels(rhs(rule_set)),
    Support = round(quality(rule_set)$support, 4),
    Confidence = round(quality(rule_set)$confidence, 4),
    Lift = round(quality(rule_set)$lift, 4),
    Count = quality(rule_set)$count
  )
}

all_rules_table <- rules_to_table(rules_clean)

#top 10 rules by lift
top_lift <- head(all_rules_table[order(-all_rules_table$Lift), ], 10)
print(top_lift)

#top 10 rules by confidence
top_confidence <- head(all_rules_table[order(-all_rules_table$Confidence), ], 10)
print(top_confidence)

#top 10 rules by support
top_support <- head(all_rules_table[order(-all_rules_table$Support), ], 10)
print(top_support)

write.csv(all_rules_table,
          "outputs/tables/association_rules_all.csv",
          row.names = FALSE)
write.csv(top_lift,
          "outputs/tables/association_rules_top_lift.csv",
          row.names = FALSE)
write.csv(top_confidence,
          "outputs/tables/association_rules_top_confidence.csv",
          row.names = FALSE)
write.csv(top_support,
          "outputs/tables/association_rules_top_support.csv",
          row.names = FALSE)



#rules for stress and sleep


#rules where the result is a stress group
#stress groups are only 30% to 40% of the data each so a confidence of 50% is never reached, therefore these rules are mined separately with lower thresholds
stress_rules <- suppressWarnings(apriori(
  transactions,
  parameter = list(
    supp = 0.01,
    conf = 0.3,
    minlen = 2,
    maxlen = 4
  ),
  appearance = list(
    rhs = c("Stress=Low", "Stress=Medium", "Stress=High"),
    default = "lhs"
  )
))

stress_rules <- sort(stress_rules, by = "lift")
stress_rules <- stress_rules[!is.redundant(stress_rules)]

stress_rules_table <- rules_to_table(stress_rules)
print(head(stress_rules_table, 10))

write.csv(stress_rules_table,
          "outputs/tables/association_rules_stress.csv",
          row.names = FALSE)

#rules where the result is a sleep category
sleep_rules <- subset(rules_clean, subset = rhs %pin% "Sleep=")
sleep_rules_table <- rules_to_table(sort(sleep_rules, by = "lift"))
print(head(sleep_rules_table, 10))

write.csv(sleep_rules_table,
          "outputs/tables/association_rules_sleep.csv",
          row.names = FALSE)

#rules that contain an activity level
activity_rules <- subset(rules_clean, subset = items %pin% "Activity=")
activity_rules_table <- rules_to_table(sort(activity_rules, by = "lift"))
print(head(activity_rules_table, 10))

write.csv(activity_rules_table,
          "outputs/tables/association_rules_activity.csv",
          row.names = FALSE)


#rule summary

rules_summary <- data.frame(
  Metric = c("Transactions",
             "Items",
             "Minimum support",
             "Minimum confidence",
             "Rules found",
             "Rules after removing redundant rules",
             "Rules with lift above 1.05",
             "Minimum lift",
             "Maximum lift",
             "Average lift"),
  Value = c(length(transactions),
            ncol(transactions),
            0.02,
            0.5,
            length(rules),
            length(rules_clean),
            sum(all_rules_table$Lift > 1.05),
            min(all_rules_table$Lift),
            max(all_rules_table$Lift),
            round(mean(all_rules_table$Lift), 4))
)
print(rules_summary)

write.csv(rules_summary,
          "outputs/model_results/association_rules_summary.csv",
          row.names = FALSE)


#visualisation

#support, confidence and lift
rules_scatter_plot <- ggplot(all_rules_table,
                             aes(x = Support, y = Confidence, color = Lift)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_gradient(low = "lightblue", high = "darkred") +
  labs(title = "Association Rules: Support vs Confidence",
       x = "Support",
       y = "Confidence") +
  theme_minimal()

print(rules_scatter_plot)
ggsave("outputs/plots/rules_scatter_plot.png",
       plot = rules_scatter_plot, width = 8, height = 6)

#top 10 rules by lift
#a lift of 1 means the items occur together as often as expected by chance
top_lift$Rule <- paste(top_lift$LHS, "=>", top_lift$RHS)

top_lift_plot <- ggplot(top_lift,
                        aes(x = reorder(Rule, Lift), y = Lift)) +
  geom_col(fill = "lightgreen", color = "black") +
  geom_hline(yintercept = 1, linetype = "dashed") +
  coord_flip() +
  labs(title = "Top 10 Association Rules by Lift",
       x = "Rule",
       y = "Lift") +
  theme_minimal()

print(top_lift_plot)
ggsave("outputs/plots/rules_top_lift_plot.png",
       plot = top_lift_plot, width = 12, height = 6)

#network graph using arulesViz
#this part is skipped if arulesViz is not installed
if (requireNamespace("arulesViz", quietly = TRUE)) {
  library(arulesViz)
  
  top_rules_graph <- head(sort(rules_clean, by = "lift"), 15)
  
  png("outputs/plots/rules_graph_plot.png",
      width = 1000, height = 800, res = 120)
  plot(top_rules_graph, method = "graph", engine = "igraph")
  dev.off()
} else {
  message("arulesViz is not installed so the graph plot was skipped")
}


#export rules dataset

#save rules object for later use
saveRDS(rules_clean, "outputs/model_results/association_rules.rds")


head(all_rules_table)
