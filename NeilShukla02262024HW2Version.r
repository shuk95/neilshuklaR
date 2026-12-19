
# Read the dataset
product_sales = read.csv("../resource/asnlib/publicdata/product_sales.csv")


# Create a new variable to represent the groups
product_sales$group <- ""

# Classify the sales into four groups
product_sales$group[product_sales$product == "TechPad" & product_sales$post_update == 0] <- "A"  # TechPad before update
product_sales$group[product_sales$product == "ElectroTab" & product_sales$post_update == 0] <- "B"  # ElectroTab before update
product_sales$group[product_sales$product == "TechPad" & product_sales$post_update == 1] <- "C"  # TechPad after update
product_sales$group[product_sales$product == "ElectroTab" & product_sales$post_update == 1] <- "D"  # ElectroTab after update


# Print the mapping between groups and labels
cat("Before\tAfter\n")
cat("TechPad (control group)\tA\tC\n")
cat("ElectroTab (treatment group)\tB\tD\n")

# Print the unique values of the 'group' variable
cat("Unique Group Values:\n")
unique_groups <- unique(product_sales$group)
for (group in unique_groups) {
  cat(group, "\t")
}

# Read the dataset
product_sales = read.csv("../resource/asnlib/publicdata/product_sales.csv")

# SOLUTION BEGINS HERE
# Calculate the mean of sales_volume for each group
group_means <- aggregate(product_sales$sales_volume, 
                         by = list(Product = product_sales$product, 
                                   Post_Update = product_sales$post_update), 
                         FUN = mean)
# Round the means to two decimal places
group_means$`x` <- round(group_means$`x`, 2)
# Print the group means
print(group_means)


# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Load the required library
library(dplyr)

# Read the dataset
data <- read.csv("../resource/asnlib/publicdata/product_sales.csv")

# Calculate average sales volume for each group before and after the update
avg_sales <- data %>%
  group_by(product, post_update) %>%
  summarize(avg_sales_volume = mean(sales_volume))

# Extract average sales volumes for TechPad and ElectroTab before and after the update
avg_techpad_before <- avg_sales %>%
  filter(product == "TechPad", post_update == 0) %>%
  pull(avg_sales_volume)

avg_techpad_after <- avg_sales %>%
  filter(product == "TechPad", post_update == 1) %>%
  pull(avg_sales_volume)

avg_electrotab_before <- avg_sales %>%
  filter(product == "ElectroTab", post_update == 0) %>%
  pull(avg_sales_volume)

avg_electrotab_after <- avg_sales %>%
  filter(product == "ElectroTab", post_update == 1) %>%
  pull(avg_sales_volume)

# Calculate Difference-in-Differences
did <- (avg_electrotab_after - avg_electrotab_before) - (avg_techpad_after - avg_techpad_before)

# Round the result to two decimal places
did <- round(did, 2)

# Print the result
print(did)







# SOLUTION BEGINS HERE
# Fit a linear regression model
model <- lm(sales_volume ~ product * post_update, data = avg_techpad_before)

# Extract the coefficient for the interaction term
did_coefficient <- coef(model)["productElectroTab:post_update1"]

# Round the coefficient to two decimal places
did <- round(did_coefficient, 2)

# Print the value of the Difference-in-Differences
print(did)


# Read data files
ticker_aapl <- read.csv("../resource/asnlib/publicdata/stock_aapl.csv", header = TRUE)
ticker_gm <- read.csv("../resource/asnlib/publicdata/stock_gm.csv", header = TRUE)
ticker_tsla <- read.csv("../resource/asnlib/publicdata/stock_tsla.csv", header = TRUE)
ticker_xom <- read.csv("../resource/asnlib/publicdata/stock_xom.csv", header = TRUE)
ticker_gspc <- read.csv("../resource/asnlib/publicdata/market_gspc.csv", header = TRUE)

# Install and load necessary libraries 
# After the initial installation, you may comment this block out the second time, and simply load the library without reinstalling it.
# Please note, loading essential libraries like PerformanceAnalytics might take a few minutes
suppressWarnings({
install.packages("PerformanceAnalytics", lib="../work/")
install.packages("xts", lib="../work/")
install.packages("lubridate", lib="../work/")
install.packages("tidyverse", lib="../work/")
install.packages("data.table", lib="../work/")})

suppressWarnings({
library(PerformanceAnalytics, lib.loc="../work/")
library(xts, lib.loc="../work/")
library(lubridate, lib.loc="../work/")
library(tidyverse, lib.loc="../work/")
library(data.table, lib.loc="../work/")})


# SOLUTION BEGINS HERE
# Function to calculate simple returns
calculate_simple_returns <- function(data) {
  # Shift the closing price by one month to calculate simple returns
  data$Prev_Close <- lag(data$Close, default = NA)
  # Calculate simple returns
  data$Simple_Return <- (data$Close - data$Prev_Close) / data$Prev_Close
  # Remove NA values
  data <- na.omit(data)
  return(data)
}
# Calculate simple returns for AAPL and GM stocks
ticker_aapl <- calculate_simple_returns(ticker_aapl)
ticker_gm <- calculate_simple_returns(ticker_gm)
# Filter data for the years 2015, 2016, and 2017
ticker_aapl <- subset(ticker_aapl, substr(Date, 1, 4) %in% c("2015", "2016", "2017"))
ticker_gm <- subset(ticker_gm, substr(Date, 1, 4) %in% c("2015", "2016", "2017"))


# Function to find month and year with maximum and minimum simple returns
find_max_min_returns <- function(data) {
  max_return <- max(data$Simple_Return)
  min_return <- min(data$Simple_Return)
  max_month_year <- data$Date[data$Simple_Return == max_return]
  min_month_year <- data$Date[data$Simple_Return == min_return]
  return(list(max_month_year = max_month_year, min_month_year = min_month_year))
}

# Find maximum and minimum simple returns for AAPL and GM stocks
aapl_max_min <- find_max_min_returns(ticker_aapl)
gm_max_min <- find_max_min_returns(ticker_gm)

# Print the results
print("AAPL:")
print(paste("Max Simple Return Month and Year:", aapl_max_min$max_month_year))
print(paste("Min Simple Return Month and Year:", aapl_max_min$min_month_year))

print("GM:")
print(paste("Max Simple Return Month and Year:", gm_max_min$max_month_year))
print(paste("Min Simple Return Month and Year:", gm_max_min$min_month_year))

# SOLUTION BEGINS HERE

# Function to calculate simple returns
calculate_simple_returns <- function(data) {
  # Shift the closing price by one month to calculate simple returns
  data$Prev_Close <- lag(data$Close, default = NA)
  # Calculate simple returns
  data$Simple_Return <- (data$Close - data$Prev_Close) / data$Prev_Close
  # Remove NA values
  data <- na.omit(data)
  return(data)
}

# Function to calculate standard deviation of simple returns
calculate_std_dev <- function(data) {
  return(sd(data$Simple_Return))
}


# Read and calculate simple returns for TSLA and XOM stocks
ticker_tsla <- read.csv("../resource/asnlib/publicdata/stock_tsla.csv", header = TRUE)
ticker_xom <- read.csv("../resource/asnlib/publicdata/stock_xom.csv", header = TRUE)

ticker_tsla <- calculate_simple_returns(ticker_tsla)
ticker_xom <- calculate_simple_returns(ticker_xom)

# Calculate standard deviation for AAPL, GM, TSLA, and XOM
std_dev_aapl <- calculate_std_dev(ticker_aapl)
std_dev_gm <- calculate_std_dev(ticker_gm)
std_dev_tsla <- calculate_std_dev(ticker_tsla)
std_dev_xom <- calculate_std_dev(ticker_xom)


# Print the results
print("Standard Deviation of Monthly Simple Returns:")
print(paste("AAPL:", round(std_dev_aapl, 4)))
print(paste("GM:", round(std_dev_gm, 4)))
print(paste("TSLA:", round(std_dev_tsla, 4)))
print(paste("XOM:", round(std_dev_xom, 4)))


# Determine least risky and most risky stocks
least_risky <- min(std_dev_aapl, std_dev_gm, std_dev_tsla, std_dev_xom)
most_risky <- max(std_dev_aapl, std_dev_gm, std_dev_tsla, std_dev_xom)


print("Least Risky Stock(s):")
if (least_risky == std_dev_aapl) {
  print("AAPL")
}
if (least_risky == std_dev_gm) {
  print("GM")
}
if (least_risky == std_dev_tsla) {
  print("TSLA")
}
if (least_risky == std_dev_xom) {
  print("XOM")
}

print("Most Risky Stock(s):")
if (most_risky == std_dev_aapl) {
  print("AAPL")
}
if (most_risky == std_dev_gm) {
  print("GM")
}
if (most_risky == std_dev_tsla) {
  print("TSLA")
}
if (most_risky == std_dev_xom) {
  print("XOM")
}

# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Read data files
ticker_aapl <- read.csv("../resource/asnlib/publicdata/stock_aapl.csv", header = TRUE)
ticker_gm <- read.csv("../resource/asnlib/publicdata/stock_gm.csv", header = TRUE)
ticker_tsla <- read.csv("../resource/asnlib/publicdata/stock_tsla.csv", header = TRUE)
ticker_xom <- read.csv("../resource/asnlib/publicdata/stock_xom.csv", header = TRUE)

# Calculate average return for each stock
average_return_aapl <- ((tail(ticker_aapl$Close, 1) - ticker_aapl$Close[1]) / ticker_aapl$Close[1]) * 100
average_return_gm <- ((tail(ticker_gm$Close, 1) - ticker_gm$Close[1]) / ticker_gm$Close[1]) * 100
average_return_tsla <- ((tail(ticker_tsla$Close, 1) - ticker_tsla$Close[1]) / ticker_tsla$Close[1]) * 100
average_return_xom <- ((tail(ticker_xom$Close, 1) - ticker_xom$Close[1]) / ticker_xom$Close[1]) * 100

# Round the results to two decimal places
average_return_aapl <- round(average_return_aapl, 2)
average_return_gm <- round(average_return_gm, 2)
average_return_tsla <- round(average_return_tsla, 2)
average_return_xom <- round(average_return_xom, 2)

# Print the results
cat("Average return for AAPL:", average_return_aapl, "%\n")
cat("Average return for GM:", average_return_gm, "%\n")
cat("Average return for TSLA:", average_return_tsla, "%\n")
cat("Average return for XOM:", average_return_xom, "%\n")

# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Read data files
ticker_tsla <- read.csv("../resource/asnlib/publicdata/stock_tsla.csv", header = TRUE)
ticker_gspc <- read.csv("../resource/asnlib/publicdata/market_gspc.csv", header = TRUE)

# Calculate monthly arithmetic average return for TSLA
average_return_tsla <- mean(ticker_tsla$Monthly_Return, na.rm = TRUE)

# Calculate monthly arithmetic average return for the market
average_return_market <- mean(ticker_gspc$return_market, na.rm = TRUE)

# Calculate the difference in average returns between TSLA and the market
difference_return <- average_return_tsla - average_return_market

# Calculate the percentage difference
percentage_difference <- (difference_return / average_return_market) * 100

# Round the percentage difference to two decimal places
percentage_difference <- round(percentage_difference, 2)

# Determine whether TSLA underperformed, overperformed, or matched the market
performance <- ifelse(difference_return < 0, "underperformed", ifelse(difference_return > 0, "overperformed", "matched"))

# Print the results
cat("TSLA stock has", performance, "the market by", abs(percentage_difference), "% based on the monthly arithmetic average return.\n")


# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Calculate cumulative return for each stock in percent
cumulative_return_aapl <- sum(ticker_aapl$Monthly_Return_Stock) * 100
cumulative_return_gm <- sum(ticker_gm$Monthly_Return_Stock) * 100
cumulative_return_tsla <- sum(ticker_tsla$Monthly_Return_Stock) * 100
cumulative_return_xom <- sum(ticker_xom$Monthly_Return_Stock) * 100

# Round the cumulative returns to two decimal places
cumulative_return_aapl <- round(cumulative_return_aapl, 2)
cumulative_return_gm <- round(cumulative_return_gm, 2)
cumulative_return_tsla <- round(cumulative_return_tsla, 2)
cumulative_return_xom <- round(cumulative_return_xom, 2)

# Print the results
cat("Cumulative return of AAPL:", cumulative_return_aapl, "%\n")
cat("Cumulative return of GM:", cumulative_return_gm, "%\n")
cat("Cumulative return of TSLA:", cumulative_return_tsla, "%\n")
cat("Cumulative return of XOM:", cumulative_return_xom, "%\n")


# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Load necessary library
library(car)

# Merge the datasets based on the common column "Date"
merged_data_aapl <- merge(ticker_aapl, ticker_gspc, by = "Date")
merged_data_gm <- merge(ticker_gm, ticker_gspc, by = "Date")
merged_data_tsla <- merge(ticker_tsla, ticker_gspc, by = "Date")
merged_data_xom <- merge(ticker_xom, ticker_gspc, by = "Date")

# Rename columns to avoid ambiguity
colnames(merged_data_aapl)[2] <- "Monthly_Return_Stock"
colnames(merged_data_gm)[2] <- "Monthly_Return_Stock"
colnames(merged_data_tsla)[2] <- "Monthly_Return_Stock"
colnames(merged_data_xom)[2] <- "Monthly_Return_Stock"

# Perform linear regression to calculate beta for each stock
beta_aapl <- lm(Monthly_Return_Stock ~ return_market, data = merged_data_aapl)
beta_gm <- lm(Monthly_Return_Stock ~ return_market, data = merged_data_gm)
beta_tsla <- lm(Monthly_Return_Stock ~ return_market, data = merged_data_tsla)
beta_xom <- lm(Monthly_Return_Stock ~ return_market, data = merged_data_xom)

# Extract beta coefficients
beta_coefficients <- c(beta_aapl$coefficients[2], beta_gm$coefficients[2], beta_tsla$coefficients[2], beta_xom$coefficients[2])

# Identify the stock with the highest beta coefficient
most_risky_stock <- c("AAPL", "GM", "TSLA", "XOM")[which.max(beta_coefficients)]

# Calculate adjusted R-squared for each stock
adjusted_r2_aapl <- summary(beta_aapl)$adj.r.squared
adjusted_r2_gm <- summary(beta_gm)$adj.r.squared
adjusted_r2_tsla <- summary(beta_tsla)$adj.r.squared
adjusted_r2_xom <- summary(beta_xom)$adj.r.squared

# Print the results
cat("Most risky stock based on beta coefficient:", most_risky_stock, "\n")
cat("Adjusted R-squared for AAPL:", adjusted_r2_aapl, "\n")
cat("Adjusted R-squared for GM:", adjusted_r2_gm, "\n")
cat("Adjusted R-squared for TSLA:", adjusted_r2_tsla, "\n")
cat("Adjusted R-squared for XOM:", adjusted_r2_xom, "\n")



# SOLUTION ENDS HERE

# Read data files
ticker_aapl <- read.csv("../resource/asnlib/publicdata/stock_aapl.csv", header = TRUE)
ticker_gm <- read.csv("../resource/asnlib/publicdata/stock_gm.csv", header = TRUE)
ticker_tsla <- read.csv("../resource/asnlib/publicdata/stock_tsla.csv", header = TRUE)
ticker_xom <- read.csv("../resource/asnlib/publicdata/stock_xom.csv", header = TRUE)

# Convert Date column to Date type for all datasets
ticker_aapl$Date <- as.Date(ticker_aapl$Date)
ticker_gm$Date <- as.Date(ticker_gm$Date)
ticker_tsla$Date <- as.Date(ticker_tsla$Date)
ticker_xom$Date <- as.Date(ticker_xom$Date)


# Calculate cumulative returns for all stocks
ticker_aapl$Cumulative_Return <- cumprod(1 + ticker_aapl$Monthly_Return)
ticker_gm$Cumulative_Return <- cumprod(1 + ticker_gm$Monthly_Return)
ticker_tsla$Cumulative_Return <- cumprod(1 + ticker_tsla$Monthly_Return)
ticker_xom$Cumulative_Return <- cumprod(1 + ticker_xom$Monthly_Return)

# SOLUTION BEGINS HERE


# SOLUTION ENDS HERE

# Load libraries needed
library(dplyr)
library(datasets)

# Load the mtcars dataset
summary(mtcars)
#?mtcars 

# SOLUTION BEGINS HERE
# Filter dataset1: cars with 4 cylinders and 6 cylinders
dataset1 <- subset(mtcars, cyl %in% c(4, 6))

# Convert 'cyl' to a categorical variable
dataset1$cyl <- factor(dataset1$cyl)

# Fit linear regression model for dataset1
lm_dataset1 <- lm(mpg ~ cyl, data = dataset1)

# Print summary of the linear regression model for dataset1
summary(lm_dataset1)

# Filter dataset2: cars with 4 cylinders and 8 cylinders
dataset2 <- subset(mtcars, cyl %in% c(4, 8))

# Convert 'cyl' to a categorical variable
dataset2$cyl <- factor(dataset2$cyl)

# Fit linear regression model for dataset2
lm_dataset2 <- lm(mpg ~ cyl, data = dataset2)

# Print summary of the linear regression model for dataset2
summary(lm_dataset2)


# SOLUTION ENDS HERE

# SOLUTION BEGINS HERE
# Compute the average mpg for cars with 4 cylinders
avg_mpg_4_cyl <- mean(mtcars$mpg[mtcars$cyl == 4])

# Compute the average mpg for cars with 6 cylinders
avg_mpg_6_cyl <- mean(mtcars$mpg[mtcars$cyl == 6])

# Compute the average mpg for cars with 8 cylinders
avg_mpg_8_cyl <- mean(mtcars$mpg[mtcars$cyl == 8])

# Round the average mpg values to two decimal places
avg_mpg_4_cyl <- round(avg_mpg_4_cyl, 2)
avg_mpg_6_cyl <- round(avg_mpg_6_cyl, 2)
avg_mpg_8_cyl <- round(avg_mpg_8_cyl, 2)

# Print the average mpg values
cat("Average mpg for cars with 4 cylinders:", avg_mpg_4_cyl, "\n")
cat("Average mpg for cars with 6 cylinders:", avg_mpg_6_cyl, "\n")
cat("Average mpg for cars with 8 cylinders:", avg_mpg_8_cyl, "\n")

# Comment on which group has the lowest average mpg
lowest_avg_mpg <- min(avg_mpg_4_cyl, avg_mpg_6_cyl, avg_mpg_8_cyl)
cat("Group with the lowest average mpg:", 
    ifelse(lowest_avg_mpg == avg_mpg_4_cyl, "4 cylinders", 
           ifelse(lowest_avg_mpg == avg_mpg_6_cyl, "6 cylinders", "8 cylinders")))

# SOLUTION ENDS HERE


