# Load necessary libraries
library(dplyr)
library(ggplot2)

# Load datasets
AADT <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/County AADT.csv") 
bridge_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/3info.csv")  # Ensure this has columns 'County', 'Condition', 'Material'

# Merge datasets by 'County'
merged_data <- inner_join(AADT, bridge_data, by = "County")

# Convert 'Condition' and 'Material' to factors
merged_data <- merged_data %>%
  mutate(Condition = as.factor(Condition))
#Material = as.factor(Material))

# Select relevant numeric columns for clustering
clustering_data <- merged_data %>%
  select(ADT)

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

ggplot(merged_data, aes(x = Cluster, y = ADT, fill = Cluster)) +
  geom_boxplot() +
  labs(
    title = "Population Distribution by Cluster",
    x = "Cluster",
    y = "Population"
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









