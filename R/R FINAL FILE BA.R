
# Install required libraries

packages <- c(
  "dplyr",
  "ggplot2",
  "tidyr",
  "readr",
  "lubridate",
  "corrplot",
  "caret",
  "pROC"
)

# Install only missing packages

new_packages <- packages[
  !(packages %in% installed.packages()[, "Package"])
]

if(length(new_packages) > 0) {
  install.packages(new_packages)
}


# Load libraries

library(dplyr)
library(ggplot2)
library(tidyr)
library(readr)
library(lubridate)
library(corrplot)
library(caret)
library(pROC)


# Import dataset

data <- read_csv(file.choose())

# Check dataset
nrow(data)
ncol(data)
names(data)
utils::str(data)
str(data)
class(data)
dim(data)
base::summary(as.data.frame(data))
base::summary(data$amount)



# Convert date and categorical variables

data <- data %>%
  mutate(
    transaction_date = dmy(transaction_date),
    is_fraud = as.factor(is_fraud),
    is_weekend = as.factor(is_weekend),
    is_night_transaction = as.factor(is_night_transaction),
    is_international = as.factor(is_international),
    pin_changed_recently = as.factor(pin_changed_recently)
  )

# Check converted data

str(data)



# Check missing values

colSums(is.na(data))

# Check duplicate transaction IDs

sum(duplicated(data$transaction_id))

# Check fraud distribution

table(data$is_fraud)

# Check fraud percentage

prop.table(table(data$is_fraud)) * 100

######EDA EXPLORATORY DATA ANALYSIS



# ==========================================
# BIG DATA ANALYTICS - FRAUD DETECTION
# DATA IMPORT AND EXPLORATORY DATA ANALYSIS
# ==========================================

# STEP 1: Load required libraries

library(ggplot2)
library(lubridate)

# STEP 2: Import dataset

data <- read.csv(file.choose(), stringsAsFactors = FALSE)

# STEP 3: Check dataset information

cat("Total Rows:", nrow(data), "\n")
cat("Total Columns:", ncol(data), "\n")

# Display column names

names(data)

# STEP 4: Convert data types

data$transaction_date <- as.Date(
  data$transaction_date,
  format = "%d-%m-%Y"
)

data$is_fraud <- as.integer(data$is_fraud)

# STEP 5: Check missing values

missing_values <- colSums(is.na(data))

print(missing_values)

# STEP 6: Check duplicate transactions

cat("Duplicate IDs:",
    sum(duplicated(data$transaction_id)))

# STEP 7: Fraud distribution

print(table(data$is_fraud))

print(prop.table(table(data$is_fraud)) * 100)

# ==========================================
# EDA ANALYSIS
# ==========================================

# STEP 8: Overall transaction statistics

cat("Average Transaction:",
    mean(data$transaction_amount, na.rm = TRUE))

cat("Median Transaction:",
    median(data$transaction_amount, na.rm = TRUE))

cat("Maximum Transaction:",
    max(data$transaction_amount, na.rm = TRUE))

cat("Minimum Transaction:",
    min(data$transaction_amount, na.rm = TRUE))

# STEP 9: Fraud summary

fraud_summary <- aggregate(
  transaction_amount ~ is_fraud,
  data = data,
  FUN = mean
)

print(fraud_summary)

# STEP 10: Fraud by payment method

payment_analysis <- aggregate(
  is_fraud ~ payment_method,
  data = data,
  FUN = mean
)

payment_analysis$Fraud_Rate <-
  payment_analysis$is_fraud * 100

print(payment_analysis)

# STEP 11: Fraud by device

device_analysis <- aggregate(
  is_fraud ~ device_type,
  data = data,
  FUN = mean
)

device_analysis$Fraud_Rate <-
  device_analysis$is_fraud * 100

print(device_analysis)

# STEP 12: Fraud by merchant category

merchant_analysis <- aggregate(
  is_fraud ~ merchant_category,
  data = data,
  FUN = mean
)

merchant_analysis$Fraud_Rate <-
  merchant_analysis$is_fraud * 100

print(merchant_analysis)

# STEP 13: Fraud by country

country_analysis <- aggregate(
  is_fraud ~ country,
  data = data,
  FUN = mean
)

country_analysis$Fraud_Rate <-
  country_analysis$is_fraud * 100

print(country_analysis)



# CHART 1: Transaction Amount Distribution

ggplot(data, aes(x = transaction_amount)) +
  geom_histogram(bins = 30, fill = "steelblue") +
  labs(
    title = "Transaction Amount Distribution",
    x = "Transaction Amount",
    y = "Frequency"
  ) +
  theme_minimal()


# CHART 2: Fraud vs Genuine Transactions

ggplot(data, aes(x = factor(is_fraud))) +
  geom_bar(fill = "coral") +
  labs(
    title = "Fraud vs Genuine Transactions",
    x = "Transaction Status",
    y = "Number of Transactions"
  ) +
  theme_minimal()


# CHART 3: Fraud by Payment Method

ggplot(payment_analysis,
       aes(x = reorder(payment_method, Fraud_Rate),
           y = Fraud_Rate)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Fraud Rate by Payment Method",
    x = "Payment Method",
    y = "Fraud Rate (%)"
  ) +
  theme_minimal()


# CHART 4: Monthly Fraud Trend

monthly_data <- aggregate(
  is_fraud ~ format(transaction_date, "%Y-%m"),
  data = data,
  FUN = sum
)

names(monthly_data) <- c("Month", "Fraud_Cases")

ggplot(monthly_data,
       aes(x = Month, y = Fraud_Cases, group = 1)) +
  geom_line(color = "red", linewidth = 1) +
  geom_point() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90)) +
  labs(
    title = "Monthly Fraud Trend",
    x = "Month",
    y = "Fraud Cases"
  )


# CHART 5: Outlier Detection

ggplot(data, aes(y = transaction_amount)) +
  geom_boxplot(fill = "orange") +
  labs(
    title = "Transaction Amount Outliers",
    y = "Transaction Amount"
  ) +
  theme_minimal()


# CHART 6: Correlation Analysis

numeric_data <- data[, c(
  "transaction_amount",
  "distance_from_home_km",
  "time_since_last_txn_hrs",
  "failed_attempts",
  "customer_age",
  "credit_score",
  "account_age_years",
  "account_balance",
  "txn_count",
  "avg_txn_amount",
  "max_txn_amount",
  "amount_vs_cust_avg",
  "merchant_fraud_rate",
  "country_fraud_rate",
  "payment_fraud_rate",
  "device_fraud_rate",
  "is_fraud"
)]

correlation_matrix <- cor(
  numeric_data,
  use = "complete.obs"
)

print(round(correlation_matrix, 2))

# Correlation heatmap

correlation_long <- as.data.frame(
  as.table(correlation_matrix)
)

ggplot(correlation_long,
       aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2() +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  labs(
    title = "Feature Correlation Heatmap",
    x = "",
    y = ""
  )



####### REgression


# ==========================================
# LOGISTIC REGRESSION - FRAUD PREDICTION
# ==========================================

# Create model dataset

model_data <- data[, c(
  "is_fraud",
  "transaction_amount",
  "distance_from_home_km",
  "time_since_last_txn_hrs",
  "failed_attempts",
  "customer_age",
  "credit_score",
  "account_age_years",
  "account_balance",
  "txn_count",
  "amount_vs_cust_avg",
  "is_weekend",
  "is_night_transaction",
  "is_international",
  "pin_changed_recently"
)]

# Remove incomplete records

model_data <- na.omit(model_data)

# Convert target into numeric

model_data$is_fraud <- as.integer(model_data$is_fraud)

# Check fraud distribution

table(model_data$is_fraud)

# Check model dataset

dim(model_data)


set.seed(123)

# Separate fraud and genuine transactions

fraud_rows <- which(model_data$is_fraud == 1)
genuine_rows <- which(model_data$is_fraud == 0)

# Stratified 80:20 split

train_fraud <- sample(
  fraud_rows,
  floor(0.80 * length(fraud_rows))
)

train_genuine <- sample(
  genuine_rows,
  floor(0.80 * length(genuine_rows))
)

train_rows <- c(train_fraud, train_genuine)

train_data <- model_data[train_rows, ]

test_data <- model_data[-train_rows, ]

# Check dataset sizes

cat("Training Records:", nrow(train_data))
cat("\nTesting Records:", nrow(test_data))

# Check class distribution

table(train_data$is_fraud)
table(test_data$is_fraud)



# Train logistic regression model

fraud_model <- glm(
  is_fraud ~
    transaction_amount +
    distance_from_home_km +
    time_since_last_txn_hrs +
    failed_attempts +
    customer_age +
    credit_score +
    account_age_years +
    account_balance +
    txn_count +
    amount_vs_cust_avg +
    is_weekend +
    is_night_transaction +
    is_international +
    pin_changed_recently,
  data = train_data,
  family = binomial(link = "logit")
)

# Display model results

print(fraud_model)

# Display model coefficients

print(coef(fraud_model))

# Display model fit statistics

print(fraud_model$deviance)
print(fraud_model$null.deviance)



# Predict probabilities on test data

predicted_probability <- predict(
  fraud_model,
  newdata = test_data,
  type = "response"
)

# Convert probabilities into fraud classification

predicted_class <- ifelse(
  predicted_probability >= 0.5,
  1,
  0
)

# Compare actual and predicted values

prediction_results <- data.frame(
  Actual = test_data$is_fraud,
  Predicted = predicted_class,
  Fraud_Probability = predicted_probability
)

# Create confusion matrix
confusion_matrix <- table(
  Actual = factor(test_data$is_fraud, levels = c(0, 1)),
  Predicted = factor(predicted_class, levels = c(0, 1))
)

# Display confusion matrix
print(confusion_matrix)

# Extract values from confusion matrix
TN <- confusion_matrix["0", "0"]
FP <- confusion_matrix["0", "1"]
FN <- confusion_matrix["1", "0"]
TP <- confusion_matrix["1", "1"]

# Calculate performance metrics
accuracy <- (TP + TN) / sum(confusion_matrix)

precision <- ifelse((TP + FP) == 0, 0, TP / (TP + FP))

recall <- ifelse((TP + FN) == 0, 0, TP / (TP + FN))

specificity <- ifelse((TN + FP) == 0, 0, TN / (TN + FP))

f1_score <- ifelse(
  (precision + recall) == 0,
  0,
  2 * precision * recall / (precision + recall)
)

# Display results
cat("Accuracy:", round(accuracy * 100, 2), "%\n")
cat("Precision:", round(precision * 100, 2), "%\n")
cat("Recall:", round(recall * 100, 2), "%\n")
cat("Specificity:", round(specificity * 100, 2), "%\n")
cat("F1 Score:", round(f1_score * 100, 2), "%\n")



# Create ROC curve data
roc_data <- data.frame(
  Actual = test_data$is_fraud,
  Probability = predicted_probability
)

roc_data <- roc_data[order(-roc_data$Probability), ]

# Calculate True Positive Rate and False Positive Rate
total_positive <- sum(roc_data$Actual == 1)
total_negative <- sum(roc_data$Actual == 0)

TPR <- cumsum(roc_data$Actual == 1) / total_positive
FPR <- cumsum(roc_data$Actual == 0) / total_negative

# Calculate AUC
AUC <- sum(diff(c(0, FPR)) * (c(0, TPR)[-length(c(0, TPR))] +
                                TPR) / 2)

cat("AUC:", round(AUC, 4), "\n")

# Plot ROC curve
plot(
  FPR, TPR,
  type = "l",
  col = "blue",
  lwd = 2,
  xlab = "False Positive Rate",
  ylab = "True Positive Rate",
  main = "ROC Curve - Fraud Detection"
)

abline(a = 0, b = 1, col = "red", lty = 2)


