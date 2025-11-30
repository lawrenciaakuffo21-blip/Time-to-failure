# Load necessary libraries

library(dplyr)
library(ggplot2)
#install.packages("tidyr")
library(tidyr)


# Load datasets

income_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/CountyMed.csv")  # Ensure this has columns 'County' and 'MedianIncome'
bridge_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/3info.csv")  # Ensure this has columns 'County', 'BridgeCondition', 'Material'

# Inspect the data
head(income_data)
head(bridge_data)

# Merge datasets by 'County'
merged_data <- inner_join(income_data, bridge_data, by = "County")

print(merged_data)

# Convert 'BridgeCondition' to a factor
merged_data <- merged_data %>%
  mutate(Condition = as.factor(Condition))

# Scale only the numeric columns (e.g., 'MedianIncome')
#numeric_data <- merged_data %>%
 # select(MedInc, Population, Business) %>%
  #scale()

numeric_data <- merged_data %>%
  dplyr::select(MedInc, Population, Business) %>%
  scale()


numeric_data <- as.data.frame(numeric_data)
colnames(numeric_data) <- c("MedInc", "Population", "Business")  # Keep column names consistent
merged_data <- merged_data %>%
  dplyr::select(-MedInc, -Population, -Business) %>%  # Remove unscaled numeric columns
  bind_cols(numeric_data)  # Add scaled numeric columns

# Perform clustering on the scaled data
clustering_data <- merged_data %>%
  dplyr::select(MedInc, Population, Business)  # Select scaled numeric columns

# Perform clustering
set.seed(123)
kmeans_result <- kmeans(numeric_data, centers =3 )

print(kmeans_result)
print(kmeans_result$cluster)
print(kmeans_result$centers)
print(kmeans_result$tot.withinss)
print(kmeans_result$betweenss)
print(kmeans_result$size)


# Add cluster results to original data
merged_data <- merged_data %>%
  mutate(Cluster = kmeans_result$cluster)

# Summarize the count and percentage of conditions in each cluster
condition_summary <- merged_data %>%
  group_by(Cluster, Condition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / sum(Count) * 100)

# View the summary
print(condition_summary)

# Step 1: Create a data frame from k-means cluster sizes
kmeans_sizes <- data.frame(
  Cluster = seq_along(kmeans_result$size),
  Total_Bridges = kmeans_result$size
)

kmeans_sizes<-kmeans_result$size



# Count bridges in each condition per cluster in merged_data
bridge_count <- merged_data %>%
  group_by(Cluster, Condition) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  complete(Cluster, Condition, fill = list(Count = 0)) 

# Merge the count data back with the main data for plotting
merged_data <- merged_data %>%
  left_join(bridge_count, by = c("Cluster", "Condition"))

# View clustered data with materials
#ggplot(merged_data, aes(x = MedInc/1000, y = Condition, color = as.factor(Cluster), shape = Material)) +
#geom_count(alpha=10) +
#scale_shape_manual(values = c(0, 1, 2, 3, 4, 5, 6, 7, 8,9)) +  # Assign shapes manually
#labs(title = "Clustered Analysis",
#x = "Median Household Income",
# y = "Bridge Condition") +
#theme_minimal()

#getwd()
#write.csv(condition_summary,"condition_summary.csv")


library(ggplot2)
library(dplyr)
str(merged_data)  # Check data structure


# Function to create a plot for each cluster with raw median income
plot_cluster_raw <- function(cluster_num) {
  ggplot(merged_data %>% filter(Cluster == cluster_num), 
         aes(x = MedInc, y = Condition, fill = Condition)) +
    geom_boxplot() +
    labs(
      title = paste("Bridge Condition vs. Median Income for Cluster", cluster_num),
      x = "Median Income",
      y = "Bridge Condition",
      fill = "Bridge Condition"
    ) +
    theme_minimal() +
    theme(legend.position = "top")
}

# Generate plots for each cluster
plot_cluster1 <- plot_cluster_raw(1)
plot_cluster2 <- plot_cluster_raw(2)
plot_cluster3 <- plot_cluster_raw(3)

# Display plots
print(plot_cluster1)
print(plot_cluster2)
print(plot_cluster3)







# Plot with updated bridge count information
ggplot(merged_data, aes(x = MedInc / 1000, y = Condition, color = as.factor(Cluster), shape = Material)) +
  geom_point(alpha = 0.8) +
  scale_shape_manual(values = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9)) +
  labs(title = "Clustered Analysis",
       x = "Median Income (in Thousands)",
       y = "Bridge Condition") +
  theme_minimal() +
  # Add text labels for bridge counts
  geom_text(aes(label = Count), 
            color = "black", hjust = -0.3, size = 3, check_overlap = TRUE)
xlim(min(merged_data$MedInc / 1000) - 50, max(merged_data$MedInc / 1000) + 100)
#xlim(min(merged_data$MedInc / 1000) - 50, max(merged_data$MedInc / 1000) + 100)  # Adjust limits

