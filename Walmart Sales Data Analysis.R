# ===============================================================================
# Walmart Sales Data Analysis - Linear Regression & Decision Trees
# Author: Carter DuBois
# Description: Comprehensive analysis of Walmart sales data using multiple
#              linear regression models and decision trees with model validation
# ===============================================================================

# Load required libraries
library(dplyr)
library(ggplot2)
library(knitr)
library(tidyverse)
library(rpart)
library(rpart.plot)

# Load the Walmart sales dataset
walmart_sales <- read.csv("Walmart_sales.csv")

# ===============================================================================
# EXPLORATORY DATA ANALYSIS
# ===============================================================================

print(paste("Dataset Dimensions:", paste(dim(walmart_sales), collapse = " x ")))
print(paste("Variables:", paste(names(walmart_sales), collapse = ", ")))

# Display data structure and summary
str(walmart_sales)
head(walmart_sales)
summary(walmart_sales)

# ===============================================================================
# DATA PREPROCESSING
# ===============================================================================

# Initial model with all variables (for reference)
initial_model <- lm(Weekly_Sales ~ ., data = walmart_sales)

# Fix date formatting - convert Date column to proper DATE format
walmart_sales <- mutate(walmart_sales, DATE = as.Date(Date, format = "%d-%m-%Y"))
walmart_sales <- select(walmart_sales, -Date)

# Model with corrected date formatting
model_1 <- lm(Weekly_Sales ~ ., data = walmart_sales)
print("Model 1 Summary (All Variables):")
print(summary(model_1))

# Remove statistically insignificant variables (Fuel_Price and DATE)
print("Removing insignificant variables: Fuel_Price and DATE (p-value > 0.05)")
model_refined <- lm(Weekly_Sales ~ . -Fuel_Price -DATE, data = walmart_sales)
print("Refined Model Summary:")
print(summary(model_refined))

# ===============================================================================
# EXPLORATORY DATA VISUALIZATION
# ===============================================================================

# Temperature vs Weekly Sales Analysis
print("Creating Temperature vs Weekly Sales visualizations...")

# Scatter plot: Temperature vs Weekly Sales
p1 <- ggplot(walmart_sales, aes(x = Temperature, y = Weekly_Sales)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Temperature vs Weekly Sales",
       x = "Temperature (°F)",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p1)

# Bar chart: Temperature bins vs Median Weekly Sales
p2 <- ggplot(walmart_sales, aes(x = cut(Temperature, breaks = 10), y = Weekly_Sales)) +
  geom_bar(stat = "summary", fun = "median", fill = "skyblue", color = "black") +
  labs(title = "Temperature Ranges vs Median Weekly Sales",
       x = "Temperature Range (°F)",
       y = "Median Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p2)

# Box plot: Temperature ranges vs Weekly Sales
p3 <- ggplot(walmart_sales, aes(x = cut(Temperature, breaks = 10), y = Weekly_Sales)) +
  geom_boxplot(fill = "lightblue", alpha = 0.7) +
  labs(title = "Weekly Sales Distribution by Temperature Range",
       x = "Temperature Range (°F)",
       y = "Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p3)

# CPI vs Weekly Sales Analysis
print("Creating CPI vs Weekly Sales visualizations...")

# Scatter plot: CPI vs Weekly Sales
p4 <- ggplot(walmart_sales, aes(x = CPI, y = Weekly_Sales)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Consumer Price Index vs Weekly Sales",
       x = "Consumer Price Index (CPI)",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p4)

# Bar chart: CPI bins vs Median Weekly Sales
p5 <- ggplot(walmart_sales, aes(x = cut(CPI, breaks = 10), y = Weekly_Sales)) +
  geom_bar(stat = "summary", fun = "median", fill = "lightgreen", color = "black") +
  labs(title = "CPI Ranges vs Median Weekly Sales",
       x = "Consumer Price Index Range",
       y = "Median Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p5)

# Holiday Flag vs Weekly Sales Analysis
print("Creating Holiday Flag vs Weekly Sales visualizations...")

# Scatter plot: Holiday Flag vs Weekly Sales
p6 <- ggplot(walmart_sales, aes(x = factor(Holiday_Flag), y = Weekly_Sales)) +
  geom_jitter(alpha = 0.4, width = 0.2, color = "purple") +
  labs(title = "Holiday Flag vs Weekly Sales",
       x = "Holiday Flag (0 = Non-Holiday, 1 = Holiday)",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p6)

# Box plot: Holiday Flag vs Weekly Sales
p7 <- ggplot(walmart_sales, aes(x = factor(Holiday_Flag), y = Weekly_Sales)) +
  geom_boxplot(fill = "plum", alpha = 0.7) +
  labs(title = "Weekly Sales Distribution: Holiday vs Non-Holiday",
       x = "Holiday Flag (0 = Non-Holiday, 1 = Holiday)",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p7)

# Store Analysis
print("Creating Store vs Weekly Sales visualizations...")

# Scatter plot: Store vs Weekly Sales
p8 <- ggplot(walmart_sales, aes(x = Store, y = Weekly_Sales)) +
  geom_point(alpha = 0.6, color = "orange") +
  labs(title = "Store Number vs Weekly Sales",
       x = "Store Number",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p8)

# Bar plot: Store vs Median Weekly Sales
p9 <- ggplot(walmart_sales, aes(x = as.factor(Store), y = Weekly_Sales)) +
  geom_bar(stat = "summary", fun = "median", fill = "coral", color = "black") +
  labs(title = "Median Weekly Sales by Store",
       x = "Store Number",
       y = "Median Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

print(p9)

# Box plot: Store vs Weekly Sales (limited y-axis for better visualization)
p10 <- ggplot(walmart_sales, aes(x = as.factor(Store), y = Weekly_Sales)) +
  geom_boxplot(fill = "lightsalmon", alpha = 0.7) +
  labs(title = "Weekly Sales Distribution by Store",
       x = "Store Number",
       y = "Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(limits = c(0, 4000000))

print(p10)

# Unemployment Analysis
print("Creating Unemployment vs Weekly Sales visualizations...")

# Scatter plot: Unemployment vs Weekly Sales
p11 <- ggplot(walmart_sales, aes(x = Unemployment, y = Weekly_Sales)) +
  geom_point(alpha = 0.6, color = "red") +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(title = "Unemployment Rate vs Weekly Sales",
       x = "Unemployment Rate (%)",
       y = "Weekly Sales ($)") +
  theme_minimal()

print(p11)

# Bar chart: Unemployment bins vs Median Weekly Sales
p12 <- ggplot(walmart_sales, aes(x = cut(Unemployment, breaks = 10), y = Weekly_Sales)) +
  geom_bar(stat = "summary", fun = "median", fill = "lightcoral", color = "black") +
  labs(title = "Unemployment Rate Ranges vs Median Weekly Sales",
       x = "Unemployment Rate Range (%)",
       y = "Median Weekly Sales ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p12)

# ===============================================================================
# TRAIN/TEST SPLIT AND MODEL VALIDATION
# ===============================================================================

print("Creating train/test split (80/20)...")

# Set seed for reproducibility
set.seed(123)

# Create train/test split (80% training, 20% testing)
train_indices <- sample(nrow(walmart_sales), nrow(walmart_sales) * 0.8)
walmart_train <- walmart_sales[train_indices, ]
walmart_test <- walmart_sales[-train_indices, ]

print(paste("Training set size:", nrow(walmart_train)))
print(paste("Testing set size:", nrow(walmart_test)))

# Fit refined model on training data
model_2 <- lm(Weekly_Sales ~ . -Fuel_Price -DATE, data = walmart_train)

# ===============================================================================
# MODEL DIAGNOSTICS
# ===============================================================================

print("Performing model diagnostics...")

# Comprehensive diagnostic plots
par(mfrow = c(2, 2))

# Residuals vs Fitted Values
plot(model_2$fitted.values, model_2$residuals,
     main = "Residuals vs Fitted Values",
     xlab = "Fitted Values", ylab = "Residuals",
     pch = 16, col = "blue")
abline(h = 0, col = "red", lty = 2)

# Actual vs Residuals
plot(model_2$fitted.values, model_2$residuals,
     main = "Fitted Values vs Residuals",
     xlab = "Fitted Values", ylab = "Residuals",
     pch = 16, col = "darkgreen")
abline(h = 0, col = "red", lty = 2)

# Histogram of Residuals
hist(model_2$residuals, breaks = 10,
     main = "Distribution of Residuals",
     xlab = "Residuals", col = "lightblue")

# Q-Q Plot for Normality Check
qqnorm(model_2$residuals, main = "Q-Q Plot: Residuals vs Normal Distribution")
qqline(model_2$residuals, col = "red")

par(mfrow = c(1, 1))  # Reset plot layout

# ===============================================================================
# MODEL PREDICTIONS AND PERFORMANCE
# ===============================================================================

print("Generating predictions and calculating performance metrics...")

# Generate predictions on test set
pred_model_2 <- predict(model_2, newdata = walmart_test)

# Example: Confidence intervals for predictions (first 10 observations)
confidence_intervals <- predict(model_2, newdata = walmart_test[1:10, ], interval = "confidence")
print("Sample Confidence Intervals (first 10 predictions):")
print(confidence_intervals)

# Calculate performance metrics
mspe_model_2 <- mean((walmart_test$Weekly_Sales - pred_model_2)^2)
mae_model_2 <- mean(abs(walmart_test$Weekly_Sales - pred_model_2))
mse_model_2 <- mean(resid(model_2)^2)
adj_r_squared <- summary(model_2)$adj.r.squared

# Performance summary
performance_metrics <- data.frame(
  Metric = c("Mean Squared Prediction Error (MSPE)", 
             "Mean Absolute Error (MAE)", 
             "Mean Squared Error (MSE)",
             "Adjusted R-squared"),
  Value = c(round(mspe_model_2, 2), 
            round(mae_model_2, 2), 
            round(mse_model_2, 2),
            round(adj_r_squared, 4))
)

print("Model Performance Metrics:")
print(performance_metrics)

# ===============================================================================
# DECISION TREE ANALYSIS
# ===============================================================================

print("Building decision tree model...")

# Build decision tree model (excluding Store, Fuel_Price, and DATE)
tree_model <- rpart(formula = Weekly_Sales ~ . -Store -Fuel_Price -DATE, 
                    data = walmart_sales,
                    method = "anova")

# Display tree summary
print("Decision Tree Summary:")
print(summary(tree_model))

# Plot decision tree
print("Generating decision tree visualizations...")

# Simple tree plot
prp(x = tree_model,
    main = "Decision Tree: Walmart Weekly Sales Prediction",
    box.palette = "RdBu",
    shadow.col = "gray")

# Detailed tree plot
rpart.plot(x = tree_model,
           main = "Detailed Decision Tree: Weekly Sales Prediction",
           box.palette = "lightblue",
           branch.lty = 3,
           shadow.col = "gray",
           nn = TRUE)

# ===============================================================================
# MODEL COMPARISON: LINEAR REGRESSION vs DECISION TREE
# ===============================================================================

# Predictions from decision tree
tree_predictions <- predict(tree_model, newdata = walmart_test)

# Calculate tree model performance
tree_mspe <- mean((walmart_test$Weekly_Sales - tree_predictions)^2)
tree_mae <- mean(abs(walmart_test$Weekly_Sales - tree_predictions))

# Model comparison
model_comparison <- data.frame(
  Model = c("Linear Regression", "Decision Tree"),
  MSPE = c(round(mspe_model_2, 2), round(tree_mspe, 2)),
  MAE = c(round(mae_model_2, 2), round(tree_mae, 2)),
  Complexity = c("Medium (Multiple predictors)", "Low (Tree structure)")
)

print("Model Comparison:")
print(model_comparison)

# ===============================================================================
# SUMMARY AND INSIGHTS
# ===============================================================================

print("=== ANALYSIS SUMMARY ===")
print("1. Key predictors: Temperature, CPI, Holiday_Flag, Store, Unemployment")
print("2. Fuel_Price and DATE were removed due to statistical insignificance")
print("3. Holiday periods show different sales patterns compared to regular periods")
print("4. Store-specific effects are significant in predicting weekly sales")
print("5. Economic factors (CPI, Unemployment) have measurable impact on sales")

print("=== MODEL RECOMMENDATIONS ===")
if(mspe_model_2 < tree_mspe) {
  print("Linear Regression model performs better for this dataset")
} else {
  print("Decision Tree model performs better for this dataset")
}

print("=== BUSINESS INSIGHTS ===")
print("- Sales patterns vary significantly across different stores")
print("- Holiday periods require special inventory and staffing considerations")
print("- Weather (temperature) impacts customer shopping behavior")
print("- Economic indicators should be monitored for sales forecasting")

print("Analysis completed successfully!")