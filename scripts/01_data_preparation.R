# ==========================================
# COMPONENT 2: DATA WRANGLING
# Step 1: Load the Dataset
# ==========================================

# 1. Install and load required package
if (!requireNamespace("foreign", quietly = TRUE)) {
  install.packages("foreign")
}

library(foreign)

# 2. Define dataset path
file_path <- "data/raw/Training Dataset.arff"

# 3. Check if the file exists
if (!file.exists(file_path)) {
  stop("Dataset file not found. Check the file location.")
}

# 4. Read ARFF dataset
phishing_data <- read.arff(file_path)

# 5. Display dataset information
cat("Dataset loaded successfully!\n")

# Number of rows and columns
dim(phishing_data)

# Column names
names(phishing_data)

# First six records
head(phishing_data)

# Dataset structure
str(phishing_data)

# Summary statistics
summary(phishing_data)


# ==========================================
# COMPONENT 2: DATA WRANGLING
# Step 2: Data Quality Check
# ==========================================

# 1. Check missing values
missing_values <- colSums(is.na(phishing_data))

cat("Missing Values per Column:\n")
print(missing_values)

cat("\nTotal Missing Values:\n")
print(sum(missing_values))


# 2. Check duplicate records
duplicate_count <- sum(duplicated(phishing_data))

cat("\nNumber of Duplicate Records:\n")
print(duplicate_count)


# 3. Check target variable distribution
cat("\nTarget Variable Distribution:\n")
print(table(phishing_data$Result))

# Calculate percentages
result_percentage <- prop.table(
  table(phishing_data$Result)
) * 100

cat("\nTarget Variable Percentage:\n")
print(round(result_percentage, 2))


# 4. Check unique values of each variable
cat("\nUnique Values per Variable:\n")

unique_values <- sapply(
  phishing_data,
  function(x) length(unique(x))
)

print(unique_values)

# ==========================================
# Step 3: Investigate Duplicate Records
# ==========================================

# 1. Separate features from target variable
feature_data <- phishing_data[
  , names(phishing_data) != "Result",
  drop = FALSE
]

# ==========================================
# Step 4: Detailed Duplicate Analysis
# ==========================================

# 1. Analyze exact duplicate groups
full_key <- do.call(
  paste,
  c(lapply(phishing_data, as.character), sep = "|")
)

full_group_sizes <- table(full_key)

exact_duplicate_groups <- sum(full_group_sizes > 1)

records_in_exact_groups <- sum(
  full_group_sizes[full_group_sizes > 1]
)

cat("Exact Duplicate Groups:\n")
print(exact_duplicate_groups)

cat("\nRecords in Exact Duplicate Groups:\n")
print(records_in_exact_groups)

cat("\nExtra Exact Duplicate Records:\n")
print(sum(duplicated(phishing_data)))


# 3. Compare class distribution
cat("\nOriginal Target Distribution:\n")
print(table(phishing_data$Result))


# 2. Create a key for each feature combination
feature_key <- do.call(
  paste,
  c(lapply(feature_data, as.character), sep = "|")
)

# 3. Count repeated feature combinations
repeated_features <- sum(duplicated(feature_key))

cat("Repeated Feature Records:\n")
print(repeated_features)

# 4. Identify feature combinations with conflicting results
result_groups <- split(
  as.character(phishing_data$Result),
  feature_key
)

conflicting_groups <- result_groups[
  sapply(result_groups, function(x) length(unique(x)) > 1)
]

cat("\nNumber of Feature Combinations with Conflicting Results:\n")
print(length(conflicting_groups))

# 2. Analyze conflicting feature groups
conflicting_records <- sum(
  feature_key %in% names(conflicting_groups)
)

cat("\nConflicting Feature Groups:\n")
print(length(conflicting_groups))

cat("\nRecords in Conflicting Groups:\n")
print(conflicting_records)


# 5. Display examples if conflicts exist
if (length(conflicting_groups) > 0) {
  cat("\nExamples of Conflicting Results:\n")
  print(head(conflicting_groups, 10))
} else {
  cat("\nNo conflicting results found.\n")
}

#Step 5: Examine Conflicting Feature Groups
# ==========================================

# Count the number of records in each conflicting group
conflicting_group_sizes <- sapply(
  conflicting_groups,
  length
)

cat("Minimum group size:\n")
print(min(conflicting_group_sizes))

cat("\nMaximum group size:\n")
print(max(conflicting_group_sizes))

cat("\nAverage group size:\n")
print(mean(conflicting_group_sizes))

# Examine the target labels in conflicting groups
conflict_summary <- data.frame(
  Group = names(conflicting_groups),
  Group_Size = conflicting_group_sizes,
  Phishing = sapply(
    conflicting_groups,
    function(x) sum(x == "-1")
  ),
  Legitimate = sapply(
    conflicting_groups,
    function(x) sum(x == "1")
  )
)

cat("\nConflicting Groups Summary:\n")
print(head(conflict_summary, 10))

# Overall distribution within conflicting records
cat("\nTarget Distribution in Conflicting Groups:\n")
print(c(
  Phishing = sum(conflict_summary$Phishing),
  Legitimate = sum(conflict_summary$Legitimate)
))

# ==========================================
# Step 6: Review Variable Types and Values
# ==========================================

# Check data types
cat("Variable Types:\n")
str(phishing_data)

# Count the number of levels in each variable
cat("\nNumber of Levels:\n")
sapply(phishing_data, nlevels)

# Display unique values for each variable
cat("\nUnique Values:\n")
lapply(phishing_data, levels)

# Check target variable
cat("\nTarget Variable:\n")
table(phishing_data$Result)

# ==========================================
# Step 7: Type Conversion
# ==========================================

# Create a working copy
phishing_clean <- phishing_data

# Convert predictor variables to numeric
feature_columns <- names(phishing_clean)[
  names(phishing_clean) != "Result"
]

phishing_clean[feature_columns] <- lapply(
  phishing_clean[feature_columns],
  function(x) as.numeric(as.character(x))
)

# Keep target variable as a factor
phishing_clean$Result <- factor(phishing_clean$Result)

# Verify data types
str(phishing_clean)

# Check dataset dimensions
dim(phishing_clean)


# ==========================================
# Step 8: Check Variable Values
# ==========================================

# Check unique values in each predictor
lapply(
  phishing_clean[names(phishing_clean) != "Result"],
  unique
)

# ==========================================
# Step 9: Final Data Quality Check
# ==========================================

# Check missing values
cat("Total Missing Values:\n")
print(sum(is.na(phishing_clean)))

# Check duplicate records
cat("\nExact Duplicate Records:\n")
print(sum(duplicated(phishing_clean)))

# Check dataset dimensions
cat("\nDataset Dimensions:\n")
print(dim(phishing_clean))

# Check target distribution
cat("\nTarget Distribution:\n")
print(table(phishing_clean$Result))


# ==========================================
# Step 10: Save Processed Dataset
# ==========================================

# Create processed folder if it does not exist
dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save processed dataset
write.csv(
  phishing_clean,
  "data/processed/phishing_clean.csv",
  row.names = FALSE
)

# Verify saved file
file.exists("data/processed/phishing_clean.csv")

# ==========================================
# Component 3: Exploratory Data Analysis
# Step 1: Summary Statistics
# ==========================================

# Summary of all variables
summary(phishing_clean)

# Summary of predictor variables
summary(
  phishing_clean[
    names(phishing_clean) != "Result"
  ]
)

# Target variable distribution
table(phishing_clean$Result)
# ==========================================
# Step 2: Target Class Distribution
# ==========================================

# Convert target labels into readable names
target_labels <- factor(
  phishing_clean$Result,
  levels = c(-1, 1),
  labels = c("Phishing", "Legitimate")
)

# Calculate class frequencies
class_counts <- table(target_labels)

# Create bar chart
barplot(
  class_counts,
  main = "Distribution of Phishing and Legitimate Websites",
  xlab = "Website Classification",
  ylab = "Number of Websites",
  col = c("tomato", "steelblue"),
  ylim = c(0, max(class_counts) * 1.15)
)

# Display percentages
round(prop.table(class_counts) * 100, 2)

# ==========================================
# Step 3: Feature Distribution
# ==========================================

par(mfrow = c(2, 2))

selected_features <- c(
  "having_IP_Address",
  "URL_Length",
  "SSLfinal_State",
  "Prefix_Suffix"
)

for (feature in selected_features) {
  
  feature_counts <- table(phishing_clean[[feature]])
  
  barplot(
    feature_counts,
    main = feature,
    xlab = "Encoded Values",
    ylab = "Frequency",
    col = "steelblue"
  )
}

par(mfrow = c(1, 1))

# ==========================================
# Step 4: Feature Distribution by Class
# ==========================================

selected_features <- c(
  "having_IP_Address",
  "URL_Length",
  "SSLfinal_State",
  "Prefix_Suffix"
)

# Convert target labels for visualization
phishing_clean$Class <- factor(
  phishing_clean$Result,
  levels = c(-1, 1),
  labels = c("Phishing", "Legitimate")
)

# Create grouped bar charts
par(mfrow = c(2, 2))

for (feature in selected_features) {
  
  feature_table <- table(
    phishing_clean[[feature]],
    phishing_clean$Class
  )
  
  barplot(
    prop.table(feature_table, margin = 2),
    beside = TRUE,
    main = feature,
    xlab = "Website class",
    ylab = "Proportion",
    col = c("tomato", "steelblue", "darkseagreen"),
    legend.text = TRUE,
    args.legend = list(
      title = "Feature value",
      x = "topright",
      cex = 0.7
    )
  )
}

par(mfrow = c(1, 1))

# ==========================================
# Step 5: Correlation Analysis
# ==========================================

# Select predictor variables only
correlation_data <- phishing_clean[
  ,
  names(phishing_clean) != "Result" &
    names(phishing_clean) != "Class"
]

# Calculate correlation matrix
correlation_matrix <- cor(correlation_data)

# Display correlation matrix
round(correlation_matrix, 2)

# Visualize correlation matrix
heatmap(
  correlation_matrix,
  main = "Correlation Matrix of Website Features",
  col = colorRampPalette(
    c("blue", "white", "red")
  )(100),
  scale = "none",
  margins = c(10, 10)
)

# ==========================================
# Step 6: Key Findings and EDA Summary
# ==========================================

# 1. Dataset overview
cat("Total Observations:", nrow(phishing_clean), "\n")
cat("Total Features:", length(feature_columns), "\n")

# 2. Target class distribution
class_counts <- table(phishing_clean$Result)
class_percentages <- prop.table(class_counts) * 100

cat("\nClass Distribution:\n")
print(class_counts)

cat("\nClass Percentages:\n")
print(round(class_percentages, 2))

# 3. Feature value distribution
selected_features <- c(
  "having_IP_Address",
  "URL_Length",
  "SSLfinal_State",
  "Prefix_Suffix"
)

cat("\nSelected Feature Distributions:\n")

for (feature in selected_features) {
  cat("\n", feature, ":\n")
  print(table(phishing_clean[[feature]]))
}
cat(
  "Total Predictors:",
  sum(!names(phishing_clean) %in% c("Result", "Class")),
  "\n"
)
# ==========================================
# Step 5.1: Identify Strongest Correlations
# ==========================================

# Extract correlations above the diagonal
correlation_pairs <- which(
  upper.tri(correlation_matrix),
  arr.ind = TRUE
)

# Create a table of correlation pairs
correlation_results <- data.frame(
  Feature_1 = rownames(correlation_matrix)[correlation_pairs[, 1]],
  Feature_2 = colnames(correlation_matrix)[correlation_pairs[, 2]],
  Correlation = correlation_matrix[correlation_pairs]
)

# Sort by absolute correlation strength
correlation_results <- correlation_results[
  order(abs(correlation_results$Correlation), decreasing = TRUE),
]

# Display the top 10 correlations
head(correlation_results, 10)

# ==========================================
# Component 4: Statistical Analysis
# Step 1: Chi-Square Tests
# ==========================================

# Select features for testing
selected_features <- c(
  "having_IP_Address",
  "SSLfinal_State",
  "Prefix_Suffix"
)

# Perform Chi-Square Tests
for (feature in selected_features) {
  
  cat("\n================================\n")
  cat("Feature:", feature, "\n")
  cat("================================\n")
  
  # Create contingency table
  feature_table <- table(
    phishing_clean[[feature]],
    phishing_clean$Result
  )
  
  print(feature_table)
  
  # Perform Chi-Square Test
  test_result <- chisq.test(feature_table)
  
  print(test_result)
}

# ==========================================
# Component 4: Statistical Analysis
# Step 2: Logistic Regression
# ==========================================

# 1. Prepare the modeling dataset
model_data <- phishing_clean[
  , !(names(phishing_clean) %in% c("Result", "Class")),
  drop = FALSE
]

# Phishing = 1, Legitimate = 0
model_data$Phishing <- ifelse(
  as.character(phishing_clean$Result) == "-1",
  1,
  0
)

# 2. Split data into training and testing sets
set.seed(123)

phishing_indices <- which(model_data$Phishing == 1)
legitimate_indices <- which(model_data$Phishing == 0)

train_indices <- c(
  sample(phishing_indices, size = floor(0.7 * length(phishing_indices))),
  sample(legitimate_indices, size = floor(0.7 * length(legitimate_indices)))
)

train_data <- model_data[train_indices, ]
test_data <- model_data[-train_indices, ]

# 3. Build Logistic Regression Model
logistic_model <- glm(
  Phishing ~ .,
  data = train_data,
  family = binomial(link = "logit")
)

# 4. Display regression results
summary(logistic_model)

# 5. Calculate Odds Ratios
odds_ratios <- exp(coef(logistic_model))

print(odds_ratios)

# Evaluate the fitted model on its held-out observations before the forest split.
logistic_probability <- predict(logistic_model, newdata = test_data, type = "response")
logistic_prediction <- factor(as.integer(logistic_probability >= 0.5), levels = 0:1)
logistic_actual <- factor(test_data$Phishing, levels = 0:1)
logistic_table <- table(Predicted = logistic_prediction, Actual = logistic_actual)
print(logistic_table)
tp <- logistic_table["1", "1"]
fp <- logistic_table["1", "0"]
fn <- logistic_table["0", "1"]
tn <- logistic_table["0", "0"]
print(round(c(Accuracy = (tp + tn) / sum(logistic_table),
              Precision = tp / (tp + fp), Recall = tp / (tp + fn),
              Specificity = tn / (tn + fp), F1 = 2 * tp / (2 * tp + fp + fn)), 4))



# ==========================================
# Component 5: Machine Learning Model
# Step 1: Random Forest - Training and Tuning
# ==========================================

# 1. Install required packages if needed
packages <- c("caret", "ranger")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(caret)
library(ranger)

# 2. Prepare dataset
ml_data <- phishing_clean[
  , !(names(phishing_clean) %in% c("Result", "Class")),
  drop = FALSE
]

# Target encoding:
# Phishing = 1, Legitimate = 0
ml_data$Phishing <- factor(
  ifelse(
    as.character(phishing_clean$Result) == "-1",
    "Phishing",
    "Legitimate"
  ),
  levels = c("Legitimate", "Phishing")
)

# 3. Split data: 70% training, 30% testing
set.seed(123)

train_indices <- createDataPartition(
  ml_data$Phishing,
  p = 0.70,
  list = FALSE
)

train_data <- ml_data[train_indices, ]
test_data <- ml_data[-train_indices, ]

cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")

# 4. Configure 5-Fold Cross-Validation
cv_control <- trainControl(
  method = "cv",
  number = 5
)

# 5. Define hyperparameter combinations
tuning_grid <- expand.grid(
  mtry = c(4, 8, 12),
  splitrule = "gini",
  min.node.size = c(1, 5, 10)
)

# 6. Train and tune Random Forest
set.seed(123)

rf_model <- train(
  Phishing ~ .,
  data = train_data,
  method = "ranger",
  trControl = cv_control,
  tuneGrid = tuning_grid,
  metric = "Accuracy",
  num.trees = 500,
  importance = "impurity"
)

# 7. Display cross-validation results
print(rf_model)

# 8. Display best hyperparameters
cat("\nBest Hyperparameters:\n")
print(rf_model$bestTune)

# 9. Display cross-validation performance
cat("\nCross-Validation Results:\n")
print(rf_model$results)

# ==========================================
# Component 5: Machine Learning Model
# Step 2: Evaluate Random Forest
# ==========================================

# 1. Predict using the testing dataset
rf_predictions <- predict(
  rf_model,
  newdata = test_data
)

# 2. Generate confusion matrix
rf_confusion <- confusionMatrix(
  data = rf_predictions,
  reference = test_data$Phishing,
  positive = "Phishing"
)

# 3. Display confusion matrix and evaluation metrics
print(rf_confusion)

# 4. Extract key performance metrics
rf_metrics <- data.frame(
  Accuracy = rf_confusion$overall["Accuracy"],
  Precision = rf_confusion$byClass["Pos Pred Value"],
  Recall = rf_confusion$byClass["Sensitivity"],
  Specificity = rf_confusion$byClass["Specificity"],
  F1_Score = rf_confusion$byClass["F1"]
)

cat("\nRandom Forest Performance Metrics:\n")
print(round(rf_metrics, 4))
