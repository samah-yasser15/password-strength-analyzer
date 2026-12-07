
# ==========================================
# Password Strength Prediction Project
# Feature Engineering & Data Preparation
# ==========================================


# Step 1: Load Cleaned Dataset

password_data <- read.csv("cleaned_passwords.csv")

# Check Dataset
head(password_data)

# Check Dimensions
dim(password_data)


# Step 2: Extract Password Length

password_data$Password_Length <- nchar(password_data$password)

head(password_data[, c("password", "Password_Length")])


# Step 3: Extract Character Diversity

password_data$Character_Diversity <-
  grepl("[a-z]", password_data$password) +
  grepl("[A-Z]", password_data$password) +
  grepl("[0-9]", password_data$password) +
  grepl("[^a-zA-Z0-9]", password_data$password)

head(password_data[, c("password", "Character_Diversity")])


# Step 4: Calculate Entropy Estimate

password_data$Character_Pool <-
  26 * grepl("[a-z]", password_data$password) +
  26 * grepl("[A-Z]", password_data$password) +
  10 * grepl("[0-9]", password_data$password) +
  32 * grepl("[^a-zA-Z0-9]", password_data$password)

password_data$Entropy_Estimate <-
  password_data$Password_Length *
  log2(password_data$Character_Pool)

head(password_data[, c(
  "password",
  "Password_Length",
  "Character_Diversity",
  "Entropy_Estimate"
)])


# Step 5: Extract Common Patterns

password_data$Common_Patterns <- as.integer(
  grepl(
    "(.)\\1{2,}|123|234|345|456|567|678|789|987|876|765|654|543|432|321|abc|bcd|cde|qwe|wer|ert|rty|password|admin|welcome|iloveyou",
    tolower(password_data$password)
  )
)

head(password_data[, c("password", "Common_Patterns")])


# Step 6: Calculate Log Guessing Time

password_data$Log_Guessing_Time <-
  log1p(password_data$offline_crack_sec)

head(password_data[, c(
  "password",
  "offline_crack_sec",
  "Log_Guessing_Time"
)])


# Step 7: Check All Engineered Features

head(password_data[, c(
  "password",
  "Password_Length",
  "Character_Diversity",
  "Entropy_Estimate",
  "Common_Patterns",
  "Log_Guessing_Time"
)])

# Check Dataset Dimensions
dim(password_data)

# Check Missing Values
colSums(is.na(password_data))


# Step 8: Check Target Variable

summary(password_data$strength)

class(password_data$strength)

length(unique(password_data$strength))


# Step 9: Select Features

model_data <- password_data[, c(
  "Password_Length",
  "Character_Diversity",
  "Entropy_Estimate",
  "Common_Patterns",
  "category",
  "strength"
)]

# Check Selected Data
head(model_data)

# Check Dimensions
dim(model_data)


# Step 10: Split Data into Training and Testing

set.seed(123)

train_index <- sample(
  1:nrow(model_data),
  size = 0.8 * nrow(model_data)
)

training_data <- model_data[train_index, ]

testing_data <- model_data[-train_index, ]


# Step 11: Check Training and Testing Data

cat("Training Data Dimensions:\n")
print(dim(training_data))

cat("Testing Data Dimensions:\n")
print(dim(testing_data))

cat("Training Data Preview:\n")
print(head(training_data))

cat("Testing Data Preview:\n")
print(head(testing_data))


# Step 12: Check Missing Values

colSums(is.na(training_data))

colSums(is.na(testing_data))

# Step 13: Build Linear Regression Model

# Convert Category into Factor
training_data$category <- as.factor(training_data$category)
testing_data$category <- as.factor(testing_data$category)

# Train Linear Regression Model
linear_model <- lm(
  strength ~ Password_Length +
    Character_Diversity +
    Entropy_Estimate +
    Common_Patterns +
    category,
  data = training_data
)

# Display Model Summary
summary(linear_model)


# Step 14: Model Evaluation

# Make Predictions
predictions <- predict(linear_model, newdata = testing_data)

# Actual Values
actual <- testing_data$strength

# Calculate RMSE
rmse <- sqrt(mean((actual - predictions)^2))

# Calculate MAE
mae <- mean(abs(actual - predictions))

# Calculate R-squared
r_squared <- 1 - sum((actual - predictions)^2) /
  sum((actual - mean(actual))^2)

# Display Results
cat("RMSE:", rmse, "\n")
cat("MAE:", mae, "\n")
cat("R-squared:", r_squared, "\n")


# Step 15: Actual vs Predicted Visualization

results <- data.frame(
  Actual = actual,
  Predicted = predictions
)

library(ggplot2)

ggplot(results, aes(x = Actual, y = Predicted)) +
  geom_point(color = "blue", alpha = 0.6, size = 2) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red",
    linewidth = 1
  ) +
  labs(
    title = "Linear Regression: Actual vs Predicted",
    x = "Actual Password Strength",
    y = "Predicted Password Strength"
  ) +
  theme_minimal()


  # Step 16
  # Step 16: Residual Analysis

# Calculate Residuals
residuals <- actual - predictions

# Create Results Data
residual_data <- data.frame(
  Predicted = predictions,
  Residuals = residuals
)

# Plot Residuals
ggplot(residual_data, aes(x = Predicted, y = Residuals)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_hline(
    yintercept = 0,
    color = "red",
    linewidth = 1
  ) +
  labs(
    title = "Residual Analysis - Linear Regression",
    x = "Predicted Values",
    y = "Residuals"
  ) +
  theme_minimal()


  # Step 17: Display Linear Regression Equation

coefficients(linear_model)

# Display Model Formula
formula(linear_model)

# Step 18: Save Trained Linear Regression Model

saveRDS(linear_model, "linear_model.rds")

cat("Linear Regression Model Saved Successfully!")

loaded_model <- readRDS("linear_model.rds")