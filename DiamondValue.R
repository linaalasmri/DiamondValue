# Step 1: Import the Dataset

# Import the dataset
diamonds <- read.csv("diamonds.csv")

# Step 2: Check Dataset Dimensions

# Check dataset dimensions
dim(diamonds)

# Step 3: Display Variable Names

# Display variable names
names(diamonds)

# Step 4: Examine Dataset Structure

# Examine the dataset structure
str(diamonds)

# Step 5: Display the First Six Records

# Display the first six rows
head(diamonds)

# Step 6: Check Missing Values

# Check missing values in each variable
colSums(is.na(diamonds))

# Step 7: Initial Data Quality Assessment

# Check duplicate records excluding the index column
sum(duplicated(diamonds[, names(diamonds) != "X"]))

# Check invalid dimensions
sum(diamonds$x <= 0)
sum(diamonds$y <= 0)
sum(diamonds$z <= 0)

# Count records with any invalid dimension
sum(diamonds$x <= 0 | diamonds$y <= 0 | diamonds$z <= 0)

# Examine the summary of the dataset
summary(diamonds)

# Step 8: Remove Invalid Dimensions and Index Column

# Create a copy of the original dataset
diamonds_clean <- diamonds

# Remove the unnecessary index column
diamonds_clean$X <- NULL

# Remove records with invalid dimensionss
diamonds_clean <- subset(diamonds_clean, x > 0 & y > 0 & z > 0)

# Check the dimensions after cleaning
dim(diamonds_clean)

# Verify that no invalid dimensions remain
sum(diamonds_clean$x <= 0 | diamonds_clean$y <= 0 | diamonds_clean$z <= 0)

# Step 9: Examine Duplicate Records

# Count remaining duplicate records
sum(duplicated(diamonds_clean))

# Extract duplicate records
duplicate_records <- diamonds_clean[duplicated(diamonds_clean), ]

# Display the first six duplicate records
head(duplicate_records)

# Calculate the percentage of duplicate records
sum(duplicated(diamonds_clean)) / nrow(diamonds_clean) * 100

# Step 10: Remove Duplicate Records

# Remove exact duplicate records
diamonds_clean <- unique(diamonds_clean)

# Verify that no duplicate records remain
sum(duplicated(diamonds_clean))

# Check dataset dimensions after removing duplicates
dim(diamonds_clean)

# Step 11: Detect Outliers Using IQR

# Select numerical variables
numeric_vars <- diamonds_clean[, sapply(diamonds_clean, is.numeric)]

# Define a function to count outliers using IQR
count_outliers <- function(x) {
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  IQR_value <- Q3 - Q1
  
  lower_bound <- Q1 - 1.5 * IQR_value
  upper_bound <- Q3 + 1.5 * IQR_value
  
  sum(x < lower_bound | x > upper_bound)
}

# Count outliers in each numerical variable
outlier_counts <- sapply(numeric_vars, count_outliers)

# Display outlier counts
outlier_counts

# Step 12: Visualize and Examine Outliers

# Visualize outliers using boxplots
par(mfrow = c(2, 4))

for (variable in names(numeric_vars)) {
  boxplot(numeric_vars[[variable]],
          main = variable,
          ylab = variable,
          col = "lightblue")
}

# Reset the plot layout
par(mfrow = c(1, 1))

# Examine records with the largest width values
head(diamonds_clean[order(diamonds_clean$y,
                          decreasing = TRUE), ])

# Examine records with the largest depth values
head(diamonds_clean[order(diamonds_clean$z,
                          decreasing = TRUE), ])


# Step 13: Identify Suspicious Records

# Extract records with suspicious dimensions
suspicious_records <- diamonds_clean[
  diamonds_clean$y > 30 | diamonds_clean$z > 30, ]

# Step 14: Calculate Depth Percentage

# Calculate depth percentage using dimensions
suspicious_records$calculated_depth <-
  (2 * suspicious_records$z /
     (suspicious_records$x + suspicious_records$y)) * 100

# Calculate the absolute difference
suspicious_records$depth_difference <-
  abs(suspicious_records$depth -
        suspicious_records$calculated_depth)

# Display the results
suspicious_records


# Step 15: Check Depth Consistency

# Check depth consistency across all records
depth_check <- diamonds_clean

depth_check$calculated_depth <-
  (2 * depth_check$z /
     (depth_check$x + depth_check$y)) * 100

depth_check$depth_difference <-
  abs(depth_check$depth - depth_check$calculated_depth)

# Step 16: Analyze Depth Discrepancies

# Display the 10 largest differences
head(depth_check[order(depth_check$depth_difference,
                       decreasing = TRUE), ], 10)

# Summarize depth differences
summary(depth_check$depth_difference)

# Count records at different discrepancy levels
sum(depth_check$depth_difference == 0)
sum(depth_check$depth_difference > 0)
sum(depth_check$depth_difference > 1)
sum(depth_check$depth_difference > 5)
sum(depth_check$depth_difference > 10)
sum(depth_check$depth_difference > 20)

# Step 17: Remove Inconsistent Records

# Identify records with large depth discrepancies
inconsistent_records <- depth_check[
  depth_check$depth_difference > 1, ]

# Sort records by depth difference
inconsistent_records <- inconsistent_records[
  order(inconsistent_records$depth_difference,
        decreasing = TRUE), ]

# Count inconsistent records
nrow(inconsistent_records)

# View all inconsistent records
View(inconsistent_records)

# Remove records with depth discrepancies greater than 1
diamonds_clean <- diamonds_clean[
  depth_check$depth_difference <= 1, ]

# Step 18: Verify and Visualize Cleaning Results

# Update numerical variables after cleaning
numeric_vars <- diamonds_clean[
  , sapply(diamonds_clean, is.numeric)]

# Check the final dataset dimensions
dim(diamonds_clean)

# Verify depth consistency after cleaning
sum(abs(diamonds_clean$depth -
          (2 * diamonds_clean$z /
             (diamonds_clean$x + diamonds_clean$y)) * 100) > 1)

# Compare boxplots before and after cleaning
par(mfrow = c(2, 2))

boxplot(depth_check$y,
        main = "Width Before Cleaning",
        ylab = "Width (mm)",
        col = "lightblue")

boxplot(diamonds_clean$y,
        main = "Width After Cleaning",
        ylab = "Width (mm)",
        col = "lightgreen")

boxplot(depth_check$z,
        main = "Depth Before Cleaning",
        ylab = "Depth (mm)",
        col = "lightblue")

boxplot(diamonds_clean$z,
        main = "Depth After Cleaning",
        ylab = "Depth (mm)",
        col = "lightgreen")

par(mfrow = c(1, 1))

# Step 19: Descriptive Statistics for Numerical Variables

# Descriptive statistics for numerical variables
descriptive_stats <- data.frame(
  Mean = sapply(numeric_vars, mean),
  Median = sapply(numeric_vars, median),
  SD = sapply(numeric_vars, sd),
  Variance = sapply(numeric_vars, var),
  Min = sapply(numeric_vars, min),
  Max = sapply(numeric_vars, max),
  Q1 = sapply(numeric_vars, quantile, probs = 0.25),
  Q3 = sapply(numeric_vars, quantile, probs = 0.75),
  IQR = sapply(numeric_vars, IQR)
)

# Round results to two decimal places
descriptive_stats <- round(descriptive_stats, 2)

# Display descriptive statistics
descriptive_stats

# View the results as a table
View(descriptive_stats)


# Step 20: Descriptive Statistics for Categorical Variables

# Descriptive statistics for categorical variables

# Cut
table(diamonds_clean$cut)
round(prop.table(table(diamonds_clean$cut)) * 100, 2)

# Color
table(diamonds_clean$color)
round(prop.table(table(diamonds_clean$color)) * 100, 2)

# Clarity
table(diamonds_clean$clarity)
round(prop.table(table(diamonds_clean$clarity)) * 100, 2)

# Step 21: Visualize Numerical Distributions

# Histograms for numerical variables
par(mfrow = c(2, 4))

for (variable in names(numeric_vars)) {
  hist(numeric_vars[[variable]],
       main = paste("Distribution of", variable),
       xlab = variable,
       ylab = "Frequency",
       col = "lightblue",
       border = "white",
       breaks = 30)
}

par(mfrow = c(1, 1))

# Step 22: Visualize Categorical Distributions

# Bar charts for categorical variables
par(mfrow = c(1, 3))

# Cut distribution
barplot(table(diamonds_clean$cut)[
  c("Fair", "Good", "Very Good", "Premium", "Ideal")],
  main = "Distribution of Cut",
  xlab = "Cut",
  ylab = "Frequency",
  col = "lightblue",
  las = 2)

# Color distribution
barplot(table(diamonds_clean$color)[
  c("D", "E", "F", "G", "H", "I", "J")],
  main = "Distribution of Color",
  xlab = "Color",
  ylab = "Frequency",
  col = "lightblue",
  las = 2)

# Clarity distribution
barplot(table(diamonds_clean$clarity)[
  c("I1", "SI2", "SI1", "VS2", "VS1",
    "VVS2", "VVS1", "IF")],
  main = "Distribution of Clarity",
  xlab = "Clarity",
  ylab = "Frequency",
  col = "lightblue",
  las = 2)

par(mfrow = c(1, 1))

# Step 23: Correlation Analysis and Numerical Relationships

# Calculate Pearson correlation matrix
correlation_matrix <- cor(numeric_vars,
                          method = "pearson")

# Display the correlation matrix
round(correlation_matrix, 3)

# View the correlation matrix
View(round(correlation_matrix, 3))

# Extract correlations with price
price_correlations <- correlation_matrix[
  rownames(correlation_matrix) != "price", "price"]

# Sort correlations by absolute strength
price_correlations <- price_correlations[
  order(abs(price_correlations), decreasing = TRUE)]

# Display correlations with price
round(price_correlations, 3)

# Scatter plots of numerical predictors against price
par(mfrow = c(2, 3))

predictors <- c("carat", "depth", "table", "x", "y", "z")

for (variable in predictors) {
  plot(diamonds_clean[[variable]],
       diamonds_clean$price,
       main = paste("Price vs", variable),
       xlab = variable,
       ylab = "Price (USD)",
       pch = 16,
       cex = 0.4,
       col = rgb(0, 0.4, 0.7, 0.15))
}

par(mfrow = c(1, 1))


# Step 24: Analyze Categorical Variables and Price

# Relationship between categorical variables and price

par(mfrow = c(1, 3))

# Price by cut
boxplot(price ~ factor(cut,
                       levels = c("Fair", "Good", "Very Good",
                                  "Premium", "Ideal")),
        data = diamonds_clean,
        main = "Price by Cut",
        xlab = "Cut",
        ylab = "Price (USD)",
        col = "lightblue",
        las = 2)

# Price by color
boxplot(price ~ factor(color,
                       levels = c("D", "E", "F", "G", "H", "I", "J")),
        data = diamonds_clean,
        main = "Price by Color",
        xlab = "Color",
        ylab = "Price (USD)",
        col = "lightblue",
        las = 2)

# Price by clarity
boxplot(price ~ factor(clarity,
                       levels = c("I1", "SI2", "SI1", "VS2",
                                  "VS1", "VVS2", "VVS1", "IF")),
        data = diamonds_clean,
        main = "Price by Clarity",
        xlab = "Clarity",
        ylab = "Price (USD)",
        col = "lightblue",
        las = 2)

par(mfrow = c(1, 1))

# Step 25: Investigate the Potential Confounding Effect of Carat

# Investigate potential confounding by carat

par(mfrow = c(1, 3))

# Carat by cut
boxplot(carat ~ factor(cut,
                       levels = c("Fair", "Good", "Very Good",
                                  "Premium", "Ideal")),
        data = diamonds_clean,
        main = "Carat by Cut",
        xlab = "Cut",
        ylab = "Carat",
        col = "lightblue",
        las = 2)

# Carat by color
boxplot(carat ~ factor(color,
                       levels = c("D", "E", "F", "G", "H", "I", "J")),
        data = diamonds_clean,
        main = "Carat by Color",
        xlab = "Color",
        ylab = "Carat",
        col = "lightblue",
        las = 2)

# Carat by clarity
boxplot(carat ~ factor(clarity,
                       levels = c("I1", "SI2", "SI1", "VS2",
                                  "VS1", "VVS2", "VVS1", "IF")),
        data = diamonds_clean,
        main = "Carat by Clarity",
        xlab = "Clarity",
        ylab = "Carat",
        col = "lightblue",
        las = 2)

par(mfrow = c(1, 1))

# Calculate median carat for each category
aggregate(carat ~ cut, data = diamonds_clean,
          FUN = median)

aggregate(carat ~ color, data = diamonds_clean,
          FUN = median)

aggregate(carat ~ clarity, data = diamonds_clean,
          FUN = median)

# Step 26: Log Transformation

# Check that price and carat are positive
sum(diamonds_clean$price <= 0)
sum(diamonds_clean$carat <= 0)

# Create log-transformed variables
diamonds_clean$log_price <- log(diamonds_clean$price)
diamonds_clean$log_carat <- log(diamonds_clean$carat)

# Compare distributions before and after transformation
par(mfrow = c(2, 2))

hist(diamonds_clean$price,
     main = "Price Before Transformation",
     xlab = "Price (USD)",
     col = "lightblue",
     border = "white",
     breaks = 30)

hist(diamonds_clean$log_price,
     main = "Price After Transformation",
     xlab = "Log Price",
     col = "lightgreen",
     border = "white",
     breaks = 30)

hist(diamonds_clean$carat,
     main = "Carat Before Transformation",
     xlab = "Carat",
     col = "lightblue",
     border = "white",
     breaks = 30)

hist(diamonds_clean$log_carat,
     main = "Carat After Transformation",
     xlab = "Log Carat",
     col = "lightgreen",
     border = "white",
     breaks = 30)

# Compare relationships before and after transformation
par(mfrow = c(1, 2))

plot(diamonds_clean$carat,
     diamonds_clean$price,
     main = "Original Relationship",
     xlab = "Carat",
     ylab = "Price (USD)",
     pch = 16,
     cex = 0.4,
     col = rgb(0, 0.4, 0.7, 0.15))

plot(diamonds_clean$log_carat,
     diamonds_clean$log_price,
     main = "Log-Transformed Relationship",
     xlab = "Log Carat",
     ylab = "Log Price",
     pch = 16,
     cex = 0.4,
     col = rgb(0, 0.4, 0.7, 0.15))

par(mfrow = c(1, 1))

# Step 27: Data Preparation and Splitting

# Prepare data for regression models

model_data <- diamonds_clean[, c(
  "price", "carat", "cut", "color", "clarity",
  "log_price", "log_carat"
)]

# Convert categorical variables to factors

model_data$cut <- factor(model_data$cut,
                         levels = c("Fair", "Good", "Very Good",
                                    "Premium", "Ideal"))

model_data$color <- factor(model_data$color,
                           levels = c("J", "I", "H", "G", "F", "E", "D"))

model_data$clarity <- factor(model_data$clarity,
                             levels = c("I1", "SI2", "SI1", "VS2",
                                        "VS1", "VVS2", "VVS1", "IF"))

# Verify data structure and missing values

str(model_data)
colSums(is.na(model_data))

# Set seed for reproducibility

set.seed(123)

# Calculate dataset sizes

n <- nrow(model_data)

n_train <- floor(0.70 * n)
n_validation <- floor(0.15 * n)

# Randomly shuffle row indices

indices <- sample(seq_len(n))

# Split indices

train_indices <- indices[1:n_train]

validation_indices <- indices[
  (n_train + 1):(n_train + n_validation)
]

test_indices <- indices[
  (n_train + n_validation + 1):n
]

# Create training, validation and testing sets

train_data <- model_data[train_indices, ]

validation_data <- model_data[validation_indices, ]

test_data <- model_data[test_indices, ]

# Check dataset dimensions

dim(train_data)
dim(validation_data)
dim(test_data)

# Verify that there is no overlap

length(intersect(train_indices, validation_indices))
length(intersect(train_indices, test_indices))
length(intersect(validation_indices, test_indices))

# Step 28: Simple Linear Regression

# Build the simple linear regression model

simple_model <- lm(price ~ carat, data = train_data)

# Display model results

summary(simple_model)

# Display model coefficients

coef(simple_model)

# Visualize the regression line

plot(train_data$carat, train_data$price,
     main = "Simple Linear Regression",
     xlab = "Carat",
     ylab = "Price (USD)",
     pch = 16,
     cex = 0.4,
     col = rgb(0, 0.4, 0.7, 0.15))

abline(simple_model, col = "red", lwd = 2)


# Step 29: Multiple Linear Regression

# Build the multiple linear regression model

multiple_model <- lm(
  price ~ carat + cut + color + clarity,
  data = train_data
)

# Display model results

summary(multiple_model)

# Display model coefficients

coef(multiple_model)

# Compare training R-squared

summary(simple_model)$r.squared

summary(multiple_model)$r.squared

# Compare training Adjusted R-squared

summary(simple_model)$adj.r.squared

summary(multiple_model)$adj.r.squared

# Step 30: Log-Transformed Multiple Linear Regression

# Build the log-transformed regression model

log_model <- lm(
  log_price ~ log_carat + cut + color + clarity,
  data = train_data
)

# Display model results

summary(log_model)

# Display model coefficients

coef(log_model)

# Display R-squared and Adjusted R-squared

summary(log_model)$r.squared

summary(log_model)$adj.r.squared

# Visualize actual vs fitted log prices

plot(train_data$log_price, fitted(log_model),
     main = "Actual vs Fitted Log Prices",
     xlab = "Actual Log Price",
     ylab = "Fitted Log Price",
     pch = 16,
     cex = 0.4,
     col = rgb(0, 0.4, 0.7, 0.15))

abline(a = 0, b = 1, col = "red", lwd = 2)

# Step 31: Residual Analysis and Model Diagnostics

# Simple Linear Regression

par(mfrow = c(2, 2), oma = c(0, 0, 3, 0))

plot(simple_model,
     which = c(1, 2, 3, 5),
     sub.caption = "Simple Linear Regression")


# Multiple Linear Regression

par(mfrow = c(2, 2), oma = c(0, 0, 3, 0))

plot(multiple_model,
     which = c(1, 2, 3, 5),
     sub.caption = "Multiple Linear Regression")


# Log-Transformed Regression

par(mfrow = c(2, 2), oma = c(0, 0, 3, 0))

plot(log_model,
     which = c(1, 2, 3, 5),
     sub.caption = "Log-Transformed Regression")


# Reset plotting layout

par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))

# Step 31 (Part 2): Multicollinearity

# Install the required package if needed

if (!requireNamespace("car", quietly = TRUE)) {
  install.packages("car")
}

# Load the package

library(car)

# Check multicollinearity in the multiple model

vif(multiple_model)

# Check multicollinearity in the log model

vif(log_model)



# Step 32: Model Evaluation and Comparison

# Generate predictions on validation data

simple_pred <- predict(simple_model,
                       newdata = validation_data)

multiple_pred <- predict(multiple_model,
                         newdata = validation_data)

log_pred <- predict(log_model,
                    newdata = validation_data)

# Convert log predictions back to USD

smearing_factor <- mean(exp(residuals(log_model)))

log_pred <- exp(log_pred) * smearing_factor

# Extract actual prices

actual <- validation_data$price

# Define model evaluation function

evaluate_model <- function(actual, predicted) {
  
  R2 <- 1 - sum((actual - predicted)^2) /
    sum((actual - mean(actual))^2)
  
  MAE <- mean(abs(actual - predicted))
  
  RMSE <- sqrt(mean((actual - predicted)^2))
  
  return(c(R2 = R2, MAE = MAE, RMSE = RMSE))
}

# Compare the three models

model_comparison <- rbind(
  Simple = evaluate_model(actual, simple_pred),
  Multiple = evaluate_model(actual, multiple_pred),
  Log = evaluate_model(actual, log_pred)
)

# Display results

round(model_comparison, 4)


# Step 33: Final Model and Predictions

# Select the final model

final_model <- log_model

# Generate predictions on test data

test_pred <- predict(final_model, newdata = test_data)

# Convert predictions back to USD

test_pred <- exp(test_pred) * smearing_factor

# Evaluate the final model

test_results <- evaluate_model(test_data$price, test_pred)

round(test_results, 4)

# Compare actual and predicted prices

prediction_results <- data.frame(
  Actual_Price = test_data$price,
  Predicted_Price = round(test_pred, 2)
)

head(prediction_results, 10)

# Create a new diamond

new_diamond <- data.frame(
  log_carat = log(1),
  cut = "Ideal",
  color = "D",
  clarity = "VS1"
)

# Predict the price of the new diamond

new_prediction <- predict(final_model, newdata = new_diamond)

new_price <- exp(new_prediction) * smearing_factor

round(new_price, 2)