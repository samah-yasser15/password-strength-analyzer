# Step 1: Import Dataset

password_data <- read.csv("passwords.csv")

# Step 2: Display first 6 rows

head(password_data)

# Step 3: Display last 6 rows

tail(password_data)

# Step 4: Dataset dimensions

dim(password_data)

# Step 5: Column names

names(password_data)

# Step 6: Dataset structure

str(password_data)

# Step 7: Statistical summary

summary(password_data)
# Step 8: Check Missing Values

colSums(is.na(password_data))
# Step 9: Remove Missing Values

password_data <- na.omit(password_data)
# Step 10: Check Dataset After Cleaning

dim(password_data)

colSums(is.na(password_data))

head(password_data)

tail(password_data)
# Step 11: Check Duplicate Passwords

sum(duplicated(password_data$password))

# Step 12: Password Categories

table(password_data$category)

# Step 13: Average Password Strength

mean(password_data$strength)

# Minimum Strength

min(password_data$strength)

# Maximum Strength

max(password_data$strength)

# Step 14: Top 10 Strongest Passwords

strongest_passwords <- password_data[order(-password_data$strength), ]

head(strongest_passwords[, c("password", "category", "strength")], 10)


# Step 15: Password Categories Visualization

ggplot(password_data, aes(x = category)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Password Categories Distribution",
    x = "Password Category",
    y = "Number of Passwords"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


  # Step 16: Password Strength Distribution

ggplot(password_data, aes(x = strength)) +
  geom_histogram(
    binwidth = 2,
    fill = "orange",
    color = "black"
  ) +
  labs(
    title = "Distribution of Password Strength",
    x = "Password Strength",
    y = "Frequency"
  ) +
  theme_minimal()

  ggplot(password_data, aes(x = category)) +
  geom_bar(fill = "steelblue") +
  theme_minimal()

  # Step 17: Password Strength Distribution

ggplot(password_data, aes(x = strength)) +
  geom_histogram(
    binwidth = 2,
    fill = "orange",
    color = "black"
  ) +
  labs(
    title = "Distribution of Password Strength",
    x = "Password Strength",
    y = "Frequency"
  ) +
  theme_minimal()


  # Step 18: Password Strength by Category

ggplot(password_data, aes(x = category, y = strength)) +
  geom_boxplot(fill = "lightblue") +
  labs(
    title = "Password Strength by Category",
    x = "Password Category",
    y = "Password Strength"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


  # Step 19: Average Password Strength by Category

average_strength <- aggregate(
  strength ~ category,
  data = password_data,
  FUN = mean
)

average_strength <- average_strength[
  order(-average_strength$strength),
]

print(average_strength)


# Step 20: Average Password Strength Visualization

ggplot(average_strength, aes(x = reorder(category, strength),
                             y = strength)) +
  geom_col(fill = "seagreen") +
  coord_flip() +
  labs(
    title = "Average Password Strength by Category",
    x = "Password Category",
    y = "Average Strength"
  ) +
  theme_minimal()


  # Step 21: Save Cleaned Dataset

write.csv(
  password_data,
  "cleaned_passwords.csv",
  row.names = FALSE
)

