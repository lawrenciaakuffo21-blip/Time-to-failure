

install.packages(c("randomForest", "gbm", "caret"))
library(randomForest)
library(gbm)
library(caret)
library(dplyr)


# Load datasets
income_data <- read.csv("C:/Users/lawre/Desktop/School Files/CountyMed.csv")  # Ensure this has columns 'County' and 'MedInc'
population_data <- read.csv("C:/Users/lawre/Desktop/School Files/CountyPop.csv")  # Ensure this has columns 'County' and 'Population'
business_data <- read.csv("C:/Users/lawre/Desktop/School Files/CountyBus.csv")  # Ensure this has columns 'County' and 'Business'
bridge_data <- read.csv("C:/Users/lawre/Desktop/School Files/3info.csv")  # Ensure this has columns 'County', 'Condition', 'Material'
AADT <- read.csv("C:/Users/lawre/Desktop/School Files/County AADT.csv")  # Ensure this has columns 'County', 'Condition', 'Material'


# Merge datasets by 'County'
merged_data <- income_data %>%
  inner_join(population_data, by = "County") %>%
  inner_join(business_data, by = "County") %>%
  inner_join(AADT, by = "County") %>%
  inner_join(bridge_data, by = "County")


# Convert 'Condition' to a factor
merged_data <- merged_data %>%
  mutate(Condition = as.factor(Condition))

merged_data$ConditionNumeric <- as.numeric(merged_data$Condition)



# Assuming your dataset is `merged_data`
set.seed(123)  # For reproducibility
trainIndex <- createDataPartition(merged_data$Condition, p = 0.7, list = FALSE)
trainData <- merged_data[trainIndex, ]
testData <- merged_data[-trainIndex, ]

# Fit the Random Forest model
set.seed(123)
rf_model <- randomForest(Condition ~ Business.x*Business.y * MedInc * Population.x*Population.y
                         * ADT, 
                         data = trainData, ntree = 500, importance = TRUE)
rf_model <- randomForest(
  Condition ~ Business.x + Business.y + MedInc + Population.x + Population.y + ADT,
  data = trainData,
  ntree = 500,
  sampsize = c(1000, 1000),  # Adjust based on class distribution
  importance = TRUE
)


# Print model summary
print(rf_model)

# Check variable importance
importance(rf_model)

rf_importance <- importance(rf_model, type = 1)
varImpPlot(rf_model)


# Predict on test set
rf_predictions <- predict(rf_model, testData)

# True labels
true_labels <- testData$Condition

# Out-of-sample accuracy
accuracy <- mean(rf_predictions == true_labels)
cat("Out-of-sample Accuracy:", accuracy, "\n")

# Confusion matrix
conf_mat <- table(Predicted = rf_predictions, Actual = true_labels)
print(conf_mat)


set.seed(123)
train_control <- trainControl(method = "cv", number = 10)

cv_model <- train(
  Condition ~ Business.x + Business.y + MedInc + Population.x + Population.y + ADT,
  data = merged_data,
  method = "rf",
  ntree = 500,
  trControl = train_control
)

print(cv_model)





rf_importance <- importance(rf_model, type = 1)
varImpPlot(rf_model)

#varImpPlot(rf_model, 
           #main = "Random Forest Feature Importance",
           #n.var = 10,
           #pch = 19,
           #cex = 1.2)

library(pdp)

# PDP for Population.x
#pdp_population <- partial(
 # rf_model, 
  #pred.var = "Population.x", 
  #train = trainData,
  #type = "prob",         # IMPORTANT: enables PDP for classification
  #which.class = 1        # choose class "Fair" or class 1
#)

library(pdp)

pdp_population <- partial(
  object = rf_model,
  pred.var = "Population.x",
  train = trainData,
  type = "classification"   # ← REQUIRED
)


pdp_business <- partial(rf_model, pred.var = "Business.x",
                        train = trainData, type = "classification")

pdp_medinc <- partial(rf_model, pred.var = "MedInc",
                      train = trainData, type = "classification")

pdp_adt <- partial(rf_model, pred.var = "ADT",
                   train = trainData, type = "classification")



# PDP for Business.x
pdp_business <- partial(
  rf_model, 
  pred.var = "Business.x", 
  train = trainData,
  type = "prob",
  which.class = 1
)

# PDP for MedInc
pdp_medinc <- partial(
  rf_model, 
  pred.var = "MedInc", 
  train = trainData,
  type = "prob",
  which.class = 1
)

# PDP for ADT
pdp_adt <- partial(
  rf_model, 
  pred.var = "ADT", 
  train = trainData,
  type = "prob",
  which.class = 1
)




par(mfrow = c(2,2))
plot(pdp_population, main = "PDP: Population.x")
plot(pdp_business, main = "PDP: Business.x")
plot(pdp_medinc, main = "PDP: MedInc")
plot(pdp_adt, main = "PDP: ADT")
par(mfrow = 1)

















#Old

# Predict on the test set
rf_predictions <- predict(rf_model, testData)

# Convert factor levels to numeric
testData$Condition <- as.numeric(as.character(testData$Condition))

# If Condition is categorical (e.g., "Fair", "Good"), convert using factor levels:
testData$Condition <- as.numeric(factor(testData$Condition, levels = c("Fair", "Good")))


# Evaluate performance
rf_mse <- mean((rf_predictions - testData$Condition)^2)
cat("Random Forest Mean Squared Error:", rf_mse, "\n")


install.packages("iml")
library(iml)
install.packages("randomForestExplainer")

library(randomForestExplainer)
installed.packages()["randomForestExplainer", ]

# Identify top interactions
interactions <- minimal_depth_interactions(rf_model)
head(interactions, n = 10)


# Wrap the Random Forest model
predictor <- Predictor$new(rf_model, data = trainData, y = trainData$ConditionNumeric)

# Explain an individual prediction
explainer <- FeatureEffect$new(predictor, feature = "Population.x", method = "pdp")
plot(explainer)


install.packages("pdp")
library(pdp)

# Generate partial dependence objects
pdp_population <- partial(rf_model, pred.var = "Population.x", train = trainData)
pdp_business <- partial(rf_model, pred.var = "Business.x", train = trainData)
pdp_medinc <- partial(rf_model, pred.var = "MedInc", train = trainData)
pdp_adt <- partial(rf_model, pred.var = "ADT", train = trainData)



par(mfrow = c(2, 2))  # Arrange plots in a 2x2 grid

# Plot for Population.x
plot(pdp_population, main = "Partial Dependence of Population.x")

# Plot for Business.x
plot(pdp_business, main = "Partial Dependence of Business.x")

# Plot for MedInc
plot(pdp_medinc, main = "Partial Dependence of Median Income (MedInc)")

# Plot for ADT
plot(pdp_adt, main = "Partial Dependence of ADT")

par(mfrow = c(1, 1))  # Reset layout to single panel
