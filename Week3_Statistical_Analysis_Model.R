# Week 3: Statistical Analysis and Predictive Modeling using R
# Project: Telco Customer Churn Analysis

# Load required libraries
library(tidyverse)
library(caret)
library(ggplot2)
library(dplyr)
library(corrplot)

# Load dataset
data <- read.csv("WA_Fn-UseC_-Telco-Customer-Churn (1).csv")

# Display dataset structure
head(data)
str(data)
summary(data)

# ==========================================
# STEP 2: DATA QUALITY CHECK
# ==========================================

# Check missing values in each column
colSums(is.na(data))

# Check total missing values in the dataset
sum(is.na(data))

# Check duplicate rows
sum(duplicated(data))

# Check dataset dimensions
dim(data)
# Check missing values in each column
colSums(is.na(data))

# Check total missing values
sum(is.na(data))

# Check duplicate records
sum(duplicated(data))

# ==========================================
# STEP 3: INVESTIGATE MISSING TOTAL CHARGES
# ==========================================

# Find records with missing TotalCharges
missing_records <- data[is.na(data$TotalCharges), ]

# Display missing records
missing_records

# Check tenure of missing records
missing_records$tenure

# Check MonthlyCharges of missing records
missing_records$MonthlyCharges

missing_records <- data[is.na(data$TotalCharges), ]

missing_records
# Find records with missing TotalCharges
missing_records <- data[is.na(data$TotalCharges), ]

# Display missing records
missing_records

# Check tenure of missing records
missing_records$tenure

# Check MonthlyCharges of missing records
missing_records$MonthlyCharges
missing_records

# STEP 4: HANDLE MISSING TOTALCHARGES

# Replace missing TotalCharges with 0
data$TotalCharges[is.na(data$TotalCharges)] <- 0

# Check missing values again
sum(is.na(data$TotalCharges))

# Verify the replacement
summary(data$TotalCharges)

# STEP 4: Handle missing TotalCharges

data$TotalCharges[is.na(data$TotalCharges)] <- 0

# Check missing values again
sum(is.na(data$TotalCharges))

# Verify replacement
summary(data$TotalCharges)

# STEP 5: CHURN DISTRIBUTION

# Count customers who stayed and left
table(data$Churn)

# Calculate churn percentage
prop.table(table(data$Churn)) * 100

# STEP 6: CHURN DISTRIBUTION VISUALIZATION

# Create churn count
churn_count <- table(data$Churn)

# Create pie chart
pie(
  churn_count,
  labels = paste(names(churn_count), churn_count),
  main = "Customer Churn Distribution",
  col = c("skyblue", "tomato"),
  border = "white"
)

# Add legend
legend(
  "topright",
  legend = c("Customers Stayed", "Customers Churned"),
  fill = c("skyblue", "tomato")
)
# STEP 7: CHURN ANALYSIS BY GENDER

# Count churn by gender
table(data$gender, data$Churn)

# Calculate churn percentage by gender
prop.table(table(data$gender, data$Churn), margin = 1) * 100

# STEP 8: CHURN ANALYSIS BY CONTRACT

# Count customers by contract and churn
table(data$Contract, data$Churn)

# Calculate churn percentage for each contract type
# STEP 9: CHURN ANALYSIS BY INTERNET SERVICE

# Count churn by Internet Service
table(data$InternetService, data$Churn)

# Calculate churn percentage for each Internet Service
prop.table(table(data$InternetService, data$Churn), margin = 1) * 100
prop.table(table(data$Contract, data$Churn), margin = 1) * 100

# STEP 10: CHURN ANALYSIS BY PAYMENT METHOD

# Count churn by payment method
table(data$PaymentMethod, data$Churn)

# Calculate churn percentage for each payment method
prop.table(table(data$PaymentMethod, data$Churn), margin = 1) * 100
# STEP 11: CHURN ANALYSIS BY TENURE

# Create tenure groups
data$TenureGroup <- cut(
  data$tenure,
  breaks = c(0, 12, 24, 48, 60, 72),
  labels = c("0-12 Months", "13-24 Months", "25-48 Months", "49-60 Months", "61-72 Months"),
  include.lowest = TRUE
)

# Count churn by tenure group
table(data$TenureGroup, data$Churn)

# Calculate churn percentage by tenure group
prop.table(table(data$TenureGroup, data$Churn), margin = 1) * 100
# STEP 12: CHURN ANALYSIS BY MONTHLY CHARGES

# Compare monthly charges for customers who stayed and churned
boxplot(
  MonthlyCharges ~ Churn,
  data = data,
  main = "Monthly Charges vs Customer Churn",
  xlab = "Customer Churn",
  ylab = "Monthly Charges",
  col = c("skyblue", "tomato")
)

# Calculate average monthly charges by churn status
aggregate(MonthlyCharges ~ Churn, data = data, mean)
# STEP 13: CHURN ANALYSIS BY TOTAL CHARGES

# Compare total charges for customers who stayed and churned
boxplot(
  TotalCharges ~ Churn,
  data = data,
  main = "Total Charges vs Customer Churn",
  xlab = "Customer Churn",
  ylab = "Total Charges",
  col = c("skyblue", "tomato")
)

# Calculate average total charges by churn status
aggregate(TotalCharges ~ Churn, data = data, mean)

# STEP 14: DESCRIPTIVE STATISTICAL ANALYSIS

# Summary statistics for Monthly Charges
summary(data$MonthlyCharges)

# Summary statistics for Total Charges
summary(data$TotalCharges)

# Summary statistics for Tenure
summary(data$tenure)

# Calculate standard deviation
sd(data$MonthlyCharges)
sd(data$TotalCharges)
sd(data$tenure)

# STEP 15: CORRELATION ANALYSIS

# Select numerical columns
numeric_data <- data[, c("tenure", "MonthlyCharges", "TotalCharges")]

# Calculate correlation
cor(numeric_data)

# Display correlation matrix
correlation_matrix <- cor(numeric_data)
print(correlation_matrix)

# STEP 16: SIMPLE LINEAR REGRESSION

# Predict Total Charges using Monthly Charges
regression_model <- lm(TotalCharges ~ MonthlyCharges, data = data)

# Display regression results
summary(regression_model)
# STEP 17: REGRESSION VISUALIZATION

# Create scatter plot
plot(
  data$MonthlyCharges,
  data$TotalCharges,
  main = "Monthly Charges vs Total Charges",
  xlab = "Monthly Charges",
  ylab = "Total Charges",
  col = "skyblue",
  pch = 19
)

# Add regression line
abline(regression_model, col = "red", lwd = 2)
# STEP 18: HYPOTHESIS TESTING

# Compare Monthly Charges between customers who stayed and churned
t_test_result <- t.test(MonthlyCharges ~ Churn, data = data)

# Display hypothesis testing results
print(t_test_result)
# STEP 19: NORMALITY TEST

# Select a random sample of 5000 observations
set.seed(123)
sample_charges <- sample(data$MonthlyCharges, 5000)

# Perform Shapiro-Wilk normality test
shapiro_test <- shapiro.test(sample_charges)

# Display results
print(shapiro_test)
# STEP 20: TRAIN-TEST SPLIT

# Set seed for reproducibility
set.seed(123)

# Create training data (80%)
train_index <- sample(1:nrow(data), 0.8 * nrow(data))

# Create training and testing datasets
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# Display dataset sizes
cat("Training data rows:", nrow(train_data), "\n")
cat("Testing data rows:", nrow(test_data), "\n")
# STEP 21: LOGISTIC REGRESSION MODEL

# Convert Churn into numeric binary values
train_data$ChurnBinary <- ifelse(train_data$Churn == "Yes", 1, 0)
test_data$ChurnBinary <- ifelse(test_data$Churn == "Yes", 1, 0)

# Build logistic regression model using training data
churn_model <- glm(
  ChurnBinary ~ tenure + MonthlyCharges + TotalCharges +
    Contract + InternetService + PaymentMethod,
  data = train_data,
  family = binomial
)

# Display model results
summary(churn_model)
# STEP 22: PREDICT CUSTOMER CHURN

# Predict churn probabilities on test data
predictions <- predict(churn_model, newdata = test_data, type = "response")

# Convert probabilities into Yes/No predictions
predicted_churn <- ifelse(predictions > 0.5, 1, 0)

# Display first 10 predictions
head(predicted_churn, 10)
# STEP 23: MODEL ACCURACY

# Compare predicted churn with actual churn
actual_churn <- test_data$ChurnBinary

# Calculate accuracy
accuracy <- mean(predicted_churn == actual_churn) * 100

# Display model accuracy
cat("Model Accuracy:", accuracy, "%\n")
# STEP 24: CONFUSION MATRIX

# Create confusion matrix
confusion_matrix <- table(
  Actual = actual_churn,
  Predicted = predicted_churn
)

# Display confusion matrix
print(confusion_matrix)
# STEP 25: MODEL PERFORMANCE METRICS

# Calculate precision
precision <- 190 / (190 + 105)

# Calculate recall
recall <- 190 / (190 + 161)

# Calculate F1 score
f1_score <- 2 * (precision * recall) / (precision + recall)

# Display metrics
cat("Precision:", round(precision * 100, 2), "%\n")
cat("Recall:", round(recall * 100, 2), "%\n")
cat("F1 Score:", round(f1_score * 100, 2), "%\n")
# STEP 26: CONFUSION MATRIX VISUALIZATION

# Create a heatmap of the confusion matrix
heatmap(
  confusion_matrix,
  main = "Customer Churn Confusion Matrix",
  xlab = "Predicted Churn",
  ylab = "Actual Churn",
  col = heat.colors(10),
  scale = "none"
)
# STEP 27: FINAL MODEL EVALUATION SUMMARY

cat("========== CUSTOMER CHURN MODEL ==========\n")
cat("Model: Logistic Regression\n")
cat("Accuracy:", round(accuracy, 2), "%\n")
cat("Precision:", round(precision * 100, 2), "%\n")
cat("Recall:", round(recall * 100, 2), "%\n")
cat("F1 Score:", round(f1_score * 100, 2), "%\n")
cat("======================================\n")
# STEP 28: SAVE MODEL PERFORMANCE RESULTS

model_results <- data.frame(
  Metric = c("Accuracy", "Precision", "Recall", "F1 Score"),
  Value = c(
    accuracy,
    precision,
    recall,
    f1_score
  )
)

write.csv(
  model_results,
  "Model_Performance_Results.csv",
  row.names = FALSE
)

print(model_results)