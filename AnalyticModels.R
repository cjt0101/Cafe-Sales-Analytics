#install.packages("dplyr")
library(dplyr)

# Basic Analysis

#setwd("C://Users//carlo//OneDrive//Desktop//BASD - Data Analytics//DA Senior Project")

# Import cafe sales dataset
cafe_sales_data <- read.csv("Cleaned_DataSet.csv")

# Select numerical columns
numeric_data <- cafe_sales_data[, c("Quantity", "Price.Per.Unit",
                         "Total.Spent")]

# Calculate mean
sapply(numeric_data, mean, na.rm = TRUE)

# Calculate median
sapply(numeric_data, median, na.rm = TRUE)

# Calculate correlation
cor(numeric_data, use = "complete.obs")


# Advanced Analytics
# Sales Trend Regression

# Calculate daily transactions and revenue
daily_sales <- cafe_sales_data %>%
  group_by(Transaction.Date) %>%
  summarise(
    Transactions = n_distinct(Transaction.ID),
    Revenue = sum(Total.Spent)
  )

# Exclude outlier
daily_sales <- daily_sales %>%
  filter(Transactions < 100)

# Calculate correlation
cor(daily_sales$Transactions, daily_sales$Revenue)

# Linear regression model
model <- lm(Revenue ~ Transactions, data = daily_sales)

# Model results
summary(model)

# Predict revenue for 25 transactions
predict(model, newdata = data.frame(Transactions = 25))

# Predict revenue for 35 transactions
predict(model, newdata = data.frame(Transactions = 35))