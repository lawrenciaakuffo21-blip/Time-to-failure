# Load necessary libraries
library(dplyr)
library(ggplot2)

# Load datasets
income_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/CountyMed.csv")  # Ensure this has columns 'County' and 'MedInc'
bridge_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/3info.csv")  # Ensure this has columns 'County', 'Condition', 'Material'

# Merge datasets by 'County'
merged_data <- inner_join(income_data, bridge_data, by = "County")

# Convert 'Condition' and 'Material' to factors
merged_data <- merged_data %>%
  mutate(Condition = as.factor(Condition))
         #Material = as.factor(Material))

# Select relevant numeric columns for clustering
clustering_data <- merged_data %>%
  select(MedInc)

# Perform k-means clustering
set.seed(123)  # For reproducibility
kmeans_result <- kmeans(clustering_data, centers = 3)

# Add cluster assignments to the merged data
merged_data <- merged_data %>%
  mutate(Cluster = as.factor(kmeans_result$cluster))

# Summarize the count and percentage of conditions in each cluster
condition_summary <- merged_data %>%
  group_by(Cluster, Condition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / sum(Count) * 100)

# Print clustering results and summary
print(kmeans_result)
print(condition_summary)


ggplot(merged_data, aes(x = Cluster, y = MedInc, fill = Cluster)) +
  geom_boxplot() +
  labs(
    title = "Income Distribution by Cluster",
    x = "Cluster",
    y = "Income"
  ) +
  theme_minimal()

ggplot(condition_summary, aes(x = Cluster, y = Percentage, fill = Condition)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Bridge Conditions by Population Cluster",
    x = "Cluster",
    y = "Percentage",
    fill = "Condition"
  ) +
  theme_minimal()


# Plot the clustering results
ggplot(merged_data, aes(x = MedInc / 1000, y = Condition, color = Cluster, shape = Material)) +
  geom_point(alpha = 0.8) +
  scale_shape_manual(values = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9)) +
  labs(
    title = "Clustered Analysis of Median Income and Bridge Condition",
    x = "Median Income (in Thousands)",
    y = "Bridge Condition",
    color = "Cluster",
    shape = "Material"
  ) +
  theme_minimal()

