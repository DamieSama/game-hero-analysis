# Load necessary packages
library(dplyr)
library(ggplot2)
library(car)

# Load the dataset
data <- read.csv("DataSet.csv")

# Check missing values
missing_values <- sapply(data, function(x) sum(is.na(x)))
print(missing_values)

# View basic information of the data
print(str(data))


# Ensure the dataset contains columns needed for KDA calculation: Kills, Deaths, Assists
if(all(c("killNum", "deathNum", "assist") %in% colnames(data))) {
  # Calculate KDA
  data$KDA <- with(data, (killNum + assist) / ifelse(deathNum == 0, 1, deathNum))
} else {
  stop("The dataset lacks columns needed for KDA calculation: Kills, Deaths, Assists")
}

# Exclude unnecessary variables
data <- data[, !names(data) %in% c("heroId", "heroName", "heroCareer", "killNum", "deathNum", "assist", "towerDamage", "towerNum", "beginPhase", "midPhase", "endPhase", "money", "moneyPerMin")]

# View the first few rows of data
head(data)


# Calculate descriptive statistics
mean_vals <- apply(data, 2, function(x) round(mean(x, na.rm = TRUE), 3))
median_vals <- apply(data, 2, function(x) round(median(x, na.rm = TRUE), 3))
sd_vals <- apply(data, 2, function(x) round(sd(x, na.rm = TRUE), 3))
min_vals <- apply(data, 2, function(x) round(min(x, na.rm = TRUE), 3))
max_vals <- apply(data, 2, function(x) round(max(x, na.rm = TRUE), 3))

# Create a data frame to store summary statistics
summary_df <- data.frame(
  Mean = mean_vals,
  Median = median_vals,
  SD = sd_vals,
  Min = min_vals,
  Max = max_vals
)

# Print the table
print(summary_df)



# Exclude unnecessary variables and select numeric variables
numeric_data <- data[, sapply(data, is.numeric)]
numeric_data <- numeric_data[, !names(numeric_data) %in% c("hotRank")]

# Set up 3x3 layout
par(mfrow = c(3, 3), mar = c(4, 4, 2, 1), cex = 0.75)

# Plot boxplots of numeric variables
for (col in names(numeric_data)) {
  boxplot(numeric_data[[col]], 
          main = paste("Boxplot of", col), 
          ylab = col, 
          col = "blue", 
          border = "black")
}

# Define function to adjust bin width
binwidth_adjust <- function(x) {
  return((max(x, na.rm = TRUE) - min(x, na.rm = TRUE)) / 20)
}

# Plot histograms of numeric variables
for (col in names(numeric_data)) {
  hist(numeric_data[[col]], breaks = seq(min(numeric_data[[col]], na.rm = TRUE), 
                                         max(numeric_data[[col]], na.rm = TRUE), 
                                         by = binwidth_adjust(numeric_data[[col]])), 
       main = paste("Histogram of", col), xlab = col, col = "blue", border = "black")
}


# Exclude unnecessary variables and select numeric variables
numeric_data <- data[, sapply(data, is.numeric)]
numeric_data <- numeric_data[, !names(numeric_data) %in% c("hotRank")]

# Set up 3x3 layout
par(mfrow = c(3, 3), mar = c(4, 4, 2, 1), cex = 0.75)

# Plot boxplots of numeric variables
for (col in names(numeric_data)) {
  boxplot(numeric_data[[col]], 
          main = paste("Boxplot of", col), 
          ylab = col, 
          col = "blue", 
          border = "black")
}

# Define function to adjust bin width
binwidth_adjust <- function(x) {
  return((max(x, na.rm = TRUE) - min(x, na.rm = TRUE)) / 20)
}

# Plot histograms of numeric variables
for (col in names(numeric_data)) {
  hist(numeric_data[[col]], breaks = seq(min(numeric_data[[col]], na.rm = TRUE), 
                                         max(numeric_data[[col]], na.rm = TRUE), 
                                         by = binwidth_adjust(numeric_data[[col]])), 
       main = paste("Histogram of", col), xlab = col, col = "blue", border = "black")
}


# Calculate correlation matrix
cor_matrix <- cor(data, use = "complete.obs")
print(cor_matrix)

# Visualize correlation matrix
library(corrplot)
corrplot(cor_matrix, method = "circle")

# Set up 3x3 layout
par(mfrow = c(3, 3), mar = c(4, 4, 2, 1), cex = 0.75)

# Plot scatter plots and linear regression lines
for (col in names(data)) {
  if (col != "hotRank") {
    plot(data[[col]], data$hotRank, 
         xlab = col, ylab = "hotRank", 
         main = paste("Scatter plot of hotRank vs", col),
         pch = 19, col = "blue")
    abline(lm(data$hotRank ~ data[[col]]), col = "red")
  }
}


# Select variables
selected_data <- data[, c("hotRank", "banRate", "showRate", "output", "mvp", "goldPlay", "score", "KDA")]

# Perform linear regression analysis
model <- lm(hotRank ~ banRate + showRate + output + mvp + goldPlay + score + KDA, data = selected_data)

# View summary of regression model
summary(model)

# Make predictions
selected_data$predicted_hotRank <- predict(model, selected_data)

# Plot scatter plot of actual vs predicted values
ggplot(selected_data, aes(x = predicted_hotRank, y = hotRank)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Predicted vs Actual hotRank",
       x = "Predicted hotRank",
       y = "Actual hotRank") +
  theme_minimal()


# Diagnostic checks

# Residuals vs Fitted plot
plot(model, which = 1, main = "Residuals vs Fitted")

# Normal Q-Q plot
plot(model, which = 2, main = "Normal Q-Q")

# Cook's distance plot
plot(model, which = 4, main = "Cook's Distance")

# Calculate VIF
vif_values <- vif(model)
print(vif_values)


# Hypothesis testing

# Scale-Location plot
plot(model, which = 3, main = "Scale-Location")

# Shapiro-Wilk test
shapiro_test <- shapiro.test(model$residuals)
print(shapiro_test)

# Load necessary packages
library(lmtest)

# Breusch-Pagan test
bp_test <- bptest(model)
print(bp_test)


# Load necessary packages
library(ggplot2)
library(car)
library(lmtest)

# Build regression model with polynomial terms
poly_model <- lm(hotRank ~ poly(banRate, 2) + poly(showRate, 2) + poly(output, 2) + poly(mvp, 2) + poly(goldPlay, 2) + poly(score, 2) + poly(KDA, 2), data = data)

# View summary of the new model
summary(poly_model)

# Residual analysis
par(mfrow = c(2, 2)) # Set up plot layout

# Residuals vs Fitted plot
plot(poly_model, which = 1, main = "Residuals vs Fitted")

# Normal Q-Q plot
plot(poly_model, which = 2, main = "Normal Q-Q")

# Scale-Location plot
plot(poly_model, which = 3, main = "Scale-Location")

# Cook's distance plot
plot(poly_model, which = 4, main = "Cook's Distance")

par(mfrow = c(1, 1)) # Restore default plot layout

# Multicollinearity test
vif_values <- vif(poly_model)
print(vif_values)

# Normality test
shapiro_test <- shapiro.test(poly_model$residuals)
print(shapiro_test)

# Homoscedasticity test
bp_test <- bptest(poly_model)
print(bp_test)


# Perform logarithmic transformation on the dependent variable
log_model <- lm(log(hotRank) ~ banRate + showRate + output + mvp + goldPlay + score + KDA, data = data)

# View summary of the new model
summary(log_model)

# Residual analysis
par(mfrow = c(2, 2)) # Set up plot layout

# Residuals vs Fitted plot
plot(log_model, which = 1, main = "Residuals vs Fitted")

# Normal Q-Q plot
plot(log_model, which = 2, main = "Normal Q-Q")

# Scale-Location plot
plot(log_model, which = 3, main = "Scale-Location")

# Cook's distance plot
plot(log_model, which = 4, main = "Cook's Distance")

par(mfrow = c(1, 1)) # Restore default plot layout

# Multicollinearity test
vif_values_log <- vif(log_model)
print(vif_values_log)

# Normality test
shapiro_test_log <- shapiro.test(log_model$residuals)
print(shapiro_test_log)

# Homoscedasticity test
bp_test_log <- bptest(log_model)
print(bp_test_log)


# Perform logarithmic transformation on the independent variables
data$log_banRate <- log(data$banRate + 1)  # Avoid log(0) issue
data$log_output <- log(data$output + 1)
data$log_goldPlay <- log(data$goldPlay + 1)

# Build a new regression model
log_x_model <- lm(hotRank ~ log_banRate + showRate + log_output + mvp + log_goldPlay + score + KDA, data = data)

# View summary of the new model
summary(log_x_model)

# Residual analysis
par(mfrow = c(2, 2)) # Set up plot layout

# Residuals vs Fitted plot
plot(log_x_model, which = 1, main = "Residuals vs Fitted")

# Normal Q-Q plot
plot(log_x_model, which = 2, main = "Normal Q-Q")

# Scale-Location plot
plot(log_x_model, which = 3, main = "Scale-Location")

# Cook's distance plot
plot(log_x_model, which = 4, main = "Cook's Distance")

par(mfrow = c(1, 1)) # Restore default plot layout

# Multicollinearity test
vif_values_log_x <- vif(log_x_model)
print(vif_values_log_x)

# Normality test
shapiro_test_log_x <- shapiro.test(log_x_model$residuals)
print(shapiro_test_log_x)

# Homoscedasticity test
bp_test_log_x <- bptest(log_x_model)
print(bp_test_log_x)


# Extract residuals from the initial model
initial_residuals <- residuals(log_x_model)

# Calculate weights: reciprocal of absolute residuals
weights <- 1 / abs(initial_residuals)

# Build Weighted Least Squares (WLS) model
wls_model <- lm(hotRank ~ log_banRate + log_output + log_goldPlay + showRate + winRate + mvp + score + KDA, data = data, weights = weights)

# View summary of WLS model
summary(wls_model)

# Residual analysis
par(mfrow = c(2, 2)) # Set up plot layout

# Residuals vs Fitted plot
plot(wls_model, which = 1, main = "Residuals vs Fitted (WLS)")

# Normal Q-Q plot
plot(wls_model, which = 2, main = "Normal Q-Q (WLS)")

# Scale-Location plot
plot(wls_model, which = 3, main = "Scale-Location (WLS)")

# Cook's distance plot
plot(wls_model, which = 4, main = "Cook's Distance (WLS)")

par(mfrow = c(1, 1)) # Restore default plot layout

# Multicollinearity test
vif_values_wls <- vif(wls_model)
print(vif_values_wls)

# Normality test
shapiro_test_wls <- shapiro.test(wls_model$residuals)
print(shapiro_test_wls)

# Homoscedasticity test
bp_test_wls <- bptest(wls_model)
print(bp_test_wls)


