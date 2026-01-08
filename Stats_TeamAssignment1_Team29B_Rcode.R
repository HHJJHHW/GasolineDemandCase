# Question 1
# Load necessary package
library(readxl)

# Open a file picker to select the Excel file manually
file_path <- file.choose()

# Read the selected file
data <- read_excel(file_path)

# Extract the gasoline consumption variable
gas_consumption <- data$gas

# Sample size and degrees of freedom
n <- length(gas_consumption)
df <- n - 1

# Sample mean and standard deviation
sample_mean <- mean(gas_consumption)
sample_sd <- sd(gas_consumption)

# Set confidence level
alpha <- 0.05

# Compute critical t-value
t_critical <- qt(alpha / 2, df, lower.tail = FALSE)

# Compute margin of error
margin_error <- t_critical * sample_sd / sqrt(n)

# Compute confidence interval
lower_bound <- sample_mean - margin_error
upper_bound <- sample_mean + margin_error

# Output
cat("95% Confidence Interval for Average Gasoline Consumption:\n")
cat("(", round(lower_bound, 2), ",", round(upper_bound, 2), ")\n")

#Question 2A
# Load library
library(readxl)

# Load data
data <- read_excel(file.choose(), sheet = 1, range = "A1:D5002")

# Rename the fourth column
names(data)[4] <- "youngsingle"
# Subset to urban households
data <- data[data$urban == "YES", ]

# Extract gas values
x <- data$gas
# Compute mean
xbar <- mean(x)

# Compute standard deviation
s <- sd(x)

# Sample size
n <- length(x)

# Standard error
se <- s / sqrt(n)
# Confidence interval
lower <- xbar - 2 * se
upper <- xbar + 2 * se
# Show result
c(lower, upper)


#QUESTION 2B 
# Subset to young and single households
data <- data[data$youngsingle == "YES", ]

# Extract gas values
x <- data$gas

# Compute mean
xbar <- mean(x)

# Compute standard deviation
s <- sd(x)

# Sample size
n <- length(x)

# Standard error
se <- s / sqrt(n)

# Confidence interval
lower <- xbar - 2 * se
upper <- xbar + 2 * se

# Show result
c(lower, upper)
