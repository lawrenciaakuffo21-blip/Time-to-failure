# Load necessary libraries
library(dplyr)
library(ggplot2)

# Load datasets
income_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/CountyMed.csv")  # Ensure this has columns 'County' and 'MedInc'
population_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/CountyPop.csv")  # Ensure this has columns 'County' and 'Population'
business_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/CountyBus.csv")  # Ensure this has columns 'County' and 'Business'
bridge_data <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/3info.csv")  # Ensure this has columns 'County', 'Condition', 'Material'
AADT <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/County AADT.csv")  # Ensure this has columns 'County', 'Condition', 'Material'


# Merge datasets by 'County'
merged_data <- income_data %>%
  inner_join(population_data, by = "County") %>%
  inner_join(business_data, by = "County") %>%
  inner_join(AADT, by = "County") %>%
  inner_join(bridge_data, by = "County")


# Convert 'Condition' to a factor
merged_data <- merged_data %>%
  mutate(Condition = as.factor(Condition))


# Scale the predictors
merged_data <- merged_data %>%
  mutate(
    BusinessScaled = scale(Business.x), scale(Business.y),
    MedIncScaled = scale(MedInc),
    PopulationScaled = scale(Population.x),scale(Population.y),
    ADTScaled = scale(ADT)
  )


#merged_data <- merged_data %>%
 # mutate(
  #  LogBusiness = log(Business.x + 1),  # Adding 1 to avoid log(0)
   # LogPopulation = log(Population.x + 1),
    #SqrtADT = sqrt(ADT),
    #MedIncSquared = MedInc^2          # Adding a polynomial term
  #)




# Convert 'Condition' to numeric for regression
merged_data <- merged_data %>%
  mutate(ConditionNumeric = as.numeric(as.factor(Condition)))

# Fit the regression model with interaction terms
model_scaled <- lm(
  ConditionNumeric ~ BusinessScaled * MedIncScaled * PopulationScaled*ADTScaled,
  data = merged_data
)

levels(merged_data$Condition)


# View the model summary
print(summary(model_scaled))

#model_main <- lm(ConditionNumeric ~ BusinessScaled + MedIncScaled + PopulationScaled + ADTScaled, 
                 #data = merged_data)
#summary(model_main)

lm_model <- lm(ConditionNumeric ~ scale(BusinessScaled) + scale(PopulationScaled) + scale(ADTScaled) + 
                 scale(BusinessScaled):scale(ADTScaled) +scale(MedIncScaled)+
                 scale(PopulationScaled):scale(ADTScaled), 
               data = merged_data)
summary(lm_model)


install.packages("relaimpo")
library(relaimpo)

# Compute relative importance
rel_importance <- calc.relimp(lm_model, type = c("lmg"), rela = TRUE)

# View results
print(rel_importance)

# Barplot of importance
barplot(sort(rel_importance$lmg, decreasing = TRUE), 
        main = "Relative Importance of Predictors", 
        xlab = "Predictors", 
        ylab = "Relative Importance")



# Ensure necessary libraries are loaded
library(ggplot2)

# Box plot for AADT vs Bridge Condition
ggplot(merged_data, aes(x = Condition, y = ADT, fill = Condition)) +
  geom_boxplot() +
  labs(title = "AADT vs Bridge Condition",
       x = "Bridge Condition",
       y = "AADT") +
  theme_minimal()

# Box plot for Business vs Bridge Condition
ggplot(merged_data, aes(x = Condition, y = Business.x, fill = Condition)) +
  geom_boxplot() +
  labs(title = "Business vs Bridge Condition",
       x = "Bridge Condition",
       y = "Business") +
  theme_minimal()

# Box plot for Population vs Bridge Condition
ggplot(merged_data, aes(x = Condition, y = Population.x, fill = Condition)) +
  geom_boxplot() +
  labs(title = "Population vs Bridge Condition",
       x = "Bridge Condition",
       y = "Population") +
  theme_minimal()

# Box plot for Median Income vs Bridge Condition
ggplot(merged_data, aes(x = Condition, y = MedInc, fill = Condition)) +
  geom_boxplot() +
  labs(title = "Median Income vs Bridge Condition",
       x = "Bridge Condition",
       y = "Median Income") +
  theme_minimal()




library(tidyr)
library(ggplot2)

# Reshape the data to a long format for faceting
merged_long <- merged_data %>%
  pivot_longer(cols = c(ADT, Population.x, Business.x, MedInc),
               names_to = "Predictor",
               values_to = "Value")

# Create a single plot with facets
ggplot(merged_long, aes(x = Value, y = Condition, fill = Condition)) +
  geom_boxplot() +
  facet_wrap(~ Predictor, scales = "free_x", ncol = 2) +
  labs(title = "Bridge Condition vs Predictors",
       x = "Predictor Value",
       y = "Bridge Condition",
       fill = "Condition") +
  theme_minimal() +
  theme(legend.position = "top")

