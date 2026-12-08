
# ============================================================
# PROJECT PART 2: CUSTOMER SEGMENTATION & ASSOCIATION RULES
# Course: ANA 505 - Data Mining
# ============================================================


# 1. LOAD LIBRARIES
# Install packages once if they are not already installed:
# install.packages(c("dplyr", "ggplot2", "cluster",
#                    "arules", "arulesViz"))

required_packages <- c("dplyr", "ggplot2", "cluster", "arules", "arulesViz")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(dplyr)
library(ggplot2)
library(cluster)
library(arules)
library(arulesViz)


# 2. LOAD AND EXPLORE DATA

DATA_PATH <- "../datasets/sales_and_customers.csv"
df <- read.csv(DATA_PATH)

# Inspect the dataset
dim(df)
head(df)
str(df)
colSums(is.na(df))


# ============================================================
# PART 1: K-MEANS CLUSTERING
# ============================================================


# 3. SELECT AND STANDARDIZE FEATURES

# Use the three variables specified in the assignment.
X <- df[, c("Age", "Income", "Annual_Spend")]

# Standardize variables so larger numerical values
# do not dominate the distance calculation.
X_scaled <- scale(X)


# 4. ELBOW METHOD

# Calculate within-cluster variation for K = 1 to 8.
set.seed(42)

inertia <- sapply(1:8, function(k) {
  kmeans(X_scaled, centers = k, nstart = 10)$tot.withinss
})

# Visualize the Elbow Method.
plot(1:8, inertia, type = "b",
     xlab = "Number of Clusters (K)",
     ylab = "Within-Cluster Sum of Squares",
     main = "Elbow Method")


# 5. SILHOUETTE SCORE

# Compare cluster quality for K = 2 to 7.
silhouette_scores <- sapply(2:7, function(k) {
  
  model <- kmeans(X_scaled, centers = k, nstart = 10)
  
  sil <- silhouette(model$cluster, dist(X_scaled))
  
  mean(sil[, 3])
})

print(silhouette_scores)

plot(2:7, silhouette_scores, type = "b",
     xlab = "Number of Clusters (K)",
     ylab = "Average Silhouette Score",
     main = "Silhouette Analysis")


# 6. APPLY K-MEANS

# Select four clusters for an interpretable segmentation.
set.seed(42)

km <- kmeans(X_scaled, centers = 4, nstart = 25)

# Add cluster assignments to the original dataset.
df$Cluster <- factor(km$cluster)


# 7. SUMMARIZE CUSTOMER SEGMENTS

# Calculate average characteristics for each cluster.
cluster_summary <- df %>%
  group_by(Cluster) %>%
  summarise(
    Customers = n(),
    Average_Age = mean(Age),
    Average_Income = mean(Income),
    Average_Spend = mean(Annual_Spend),
    Average_Visits = mean(Number_of_Visits),
    .groups = "drop"
  )

print(cluster_summary)


# 8. VISUALIZE CLUSTERS

# Display customer segments using Age and Annual Spend.
ggplot(df, aes(x = Age, y = Annual_Spend,
               color = Cluster)) +
  geom_point(size = 3) +
  labs(
    title = "Customer Segmentation Using K-Means",
    x = "Age",
    y = "Annual Spend"
  ) +
  theme_minimal()


# Additional visualization: Income vs Annual Spend.
ggplot(df, aes(x = Income, y = Annual_Spend,
               color = Cluster)) +
  geom_point(size = 3) +
  labs(title = "Customer Clusters: Income vs Spend") +
  theme_minimal()


# ============================================================
# PART 2: ASSOCIATION RULE MINING
# ============================================================


# 9. PREPARE CATEGORICAL VARIABLES

# The dataset has no Transactions column.
# We use customer characteristics as suggested in the assignment.

# Divide Age into three groups.
df$Age_Group <- cut(
  df$Age,
  breaks = c(-Inf, 35, 55, Inf),
  labels = c("Young", "Middle_Aged", "Senior")
)

# Divide Income and Annual Spend into three approximately
# equally sized groups using quantiles.
df$Income_Group <- factor(
  ntile(df$Income, 3),
  levels = 1:3,
  labels = c("Low", "Medium", "High")
)

df$Spend_Group <- factor(
  ntile(df$Annual_Spend, 3),
  levels = 1:3,
  labels = c("Low", "Medium", "High")
)


# 10. CREATE TRANSACTIONS

# Each customer becomes one transaction containing
# their channel, satisfaction, age, income, and spending group.

transactions <- lapply(1:nrow(df), function(i) {
  c(
    paste0("Channel=", df$Preferred_Channel[i]),
    paste0("Satisfaction=", df$Customer_Satisfaction[i]),
    paste0("Age=", df$Age_Group[i]),
    paste0("Income=", df$Income_Group[i]),
    paste0("Spend=", df$Spend_Group[i])
  )
})

# Convert the list into an arules transaction object.
trans <- as(transactions, "transactions")

# Inspect transactions.
inspect(trans[1:5])


# 11. APPLY APRIORI ALGORITHM

# Minimum support: 5% of customers.
# Minimum confidence: 50%.

rules <- apriori(
  trans,
  parameter = list(
    supp = 0.05,
    conf = 0.50,
    minlen = 2
  )
)


# 12. FILTER AND RANK ASSOCIATION RULES

# Keep positive associations with lift greater than 1.
strong_rules <- subset(rules, lift > 1)

# Sort rules by lift.
strong_rules <- sort(strong_rules, by = "lift",
                     decreasing = TRUE)

# Display the ten strongest rules.
inspect(head(strong_rules, 10))


# 13. VISUALIZE ASSOCIATION RULES

if (length(strong_rules) > 0) {
  
  top_rules <- head(strong_rules, 10)
  
  # Support, confidence, and lift visualization.
  plot(top_rules,
       method = "scatterplot",
       measure = c("support", "confidence"),
       shading = "lift")
  
  # Association rule network graph.
  plot(top_rules, method = "graph")
}


# ============================================================
# PART 3: INTEGRATION OF INSIGHTS
# ============================================================


# 14. CUSTOMER SATISFACTION BY CLUSTER

# Calculate satisfaction percentages within each cluster.
satisfaction <- prop.table(
  table(df$Cluster, df$Customer_Satisfaction),
  margin = 1
) * 100

print(round(satisfaction, 2))


# Visualize satisfaction distribution.
satisfaction_df <- as.data.frame(
  prop.table(
    table(df$Cluster, df$Customer_Satisfaction),
    margin = 1
  )
)

ggplot(satisfaction_df,
       aes(x = Var1, y = Freq, fill = Var2)) +
  geom_col() +
  labs(
    title = "Customer Satisfaction by Cluster",
    x = "Cluster",
    y = "Proportion of Customers",
    fill = "Satisfaction"
  ) +
  theme_minimal()


# 15. PREFERRED CHANNEL BY CLUSTER

# Examine shopping channel preferences across segments.
channel <- prop.table(
  table(df$Cluster, df$Preferred_Channel),
  margin = 1
) * 100

print(round(channel, 2))


# ============================================================
# 16. SAVE RESULTS
# ============================================================

# Save customer assignments and cluster summaries.
write.csv(df, "customer_clustering_results.csv",
          row.names = FALSE)

write.csv(cluster_summary, "cluster_summary.csv",
          row.names = FALSE)

# Save association rules.
if (length(strong_rules) > 0) {
  write(
    capture.output(inspect(strong_rules)),
    file = "association_rules.txt"
  )
}

# ============================================================
# END OF PROJECT
# ============================================================
