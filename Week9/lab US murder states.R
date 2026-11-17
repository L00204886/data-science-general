# ============================================================
# Multiple Linear Regression Preparation Using state.x77
# ============================================================

# Clear the current environment
rm(list = ls())

# ------------------------------------------------------------
# 1. Import/load the dataset
# ------------------------------------------------------------

# state.x77 is included in the base R datasets package.
# Therefore, it does not normally need to be copied into the
# working directory.

data("state.x77")

# Examine the original dataset
class(state.x77)      # state.x77 is a matrix
dim(state.x77)
head(state.x77)
summary(state.x77)


# ------------------------------------------------------------
# 2. Convert state.x77 to a data frame
# ------------------------------------------------------------

state_data <- as.data.frame(state.x77)

# Add the state names as a separate column
state_data$State <- rownames(state.x77)

# Move the State column to the beginning
state_data <- state_data[, c("State", setdiff(names(state_data), "State"))]

# Examine the data frame
class(state_data)
str(state_data)
head(state_data)
summary(state_data)


# ------------------------------------------------------------
# Select the variables required for this analysis
# ------------------------------------------------------------

# Murder is the response variable.
# Population, Illiteracy, Income and Frost are predictors.

analysis_data <- state_data[
  ,
  c("State", "Murder", "Population", "Illiteracy", "Income", "Frost")
]

# Check for missing values
colSums(is.na(analysis_data))


# ------------------------------------------------------------
# 3a. Examine linearity using pairs()
# ------------------------------------------------------------

# Create a pairs plot for the numeric variables
pairs(
  analysis_data[, -1],
  main = "Scatterplot Matrix for State Variables",
  pch = 19,
  col = "steelblue"
)

# Add fitted regression lines to a pairs plot
panel_with_line <- function(x, y, ...) {
  points(x, y, ...)
  abline(lm(y ~ x), col = "red", lwd = 2)
}

pairs(
  analysis_data[, -1],
  lower.panel = panel_with_line,
  upper.panel = panel.smooth,
  main = "Linearity Between State Variables",
  pch = 19,
  col = "steelblue"
)


# ------------------------------------------------------------
# Examine individual relationships with Murder
# ------------------------------------------------------------

par(mfrow = c(2, 2))

plot(
  analysis_data$Population,
  analysis_data$Murder,
  main = "Murder vs Population",
  xlab = "Population",
  ylab = "Murder rate",
  pch = 19,
  col = "steelblue"
)
abline(
  lm(Murder ~ Population, data = analysis_data),
  col = "red",
  lwd = 2
)

plot(
  analysis_data$Illiteracy,
  analysis_data$Murder,
  main = "Murder vs Illiteracy",
  xlab = "Illiteracy rate",
  ylab = "Murder rate",
  pch = 19,
  col = "steelblue"
)
abline(
  lm(Murder ~ Illiteracy, data = analysis_data),
  col = "red",
  lwd = 2
)

plot(
  analysis_data$Income,
  analysis_data$Murder,
  main = "Murder vs Income",
  xlab = "Average income",
  ylab = "Murder rate",
  pch = 19,
  col = "steelblue"
)
abline(
  lm(Murder ~ Income, data = analysis_data),
  col = "red",
  lwd = 2
)

plot(
  analysis_data$Frost,
  analysis_data$Murder,
  main = "Murder vs Frost",
  xlab = "Frost",
  ylab = "Murder rate",
  pch = 19,
  col = "steelblue"
)
abline(
  lm(Murder ~ Frost, data = analysis_data),
  col = "red",
  lwd = 2
)

par(mfrow = c(1, 1))


# ------------------------------------------------------------
# Check correlations
# ------------------------------------------------------------

correlation_matrix <- cor(
  analysis_data[, -1],
  use = "complete.obs",
  method = "pearson"
)

round(correlation_matrix, 3)

# Show correlations with Murder only
murder_correlations <- correlation_matrix["Murder", ]
sort(murder_correlations, decreasing = TRUE)

# Optional correlation significance tests
cor.test(
  analysis_data$Murder,
  analysis_data$Population,
  method = "pearson"
)

cor.test(
  analysis_data$Murder,
  analysis_data$Illiteracy,
  method = "pearson"
)

cor.test(
  analysis_data$Murder,
  analysis_data$Income,
  method = "pearson"
)

cor.test(
  analysis_data$Murder,
  analysis_data$Frost,
  method = "pearson"
)

# Do not automatically remove a predictor only because it has a
# weak correlation with Murder. Its contribution should also be
# checked in the final multiple regression model.


# ------------------------------------------------------------
# 3b. Check for outliers
# ------------------------------------------------------------

# Boxplots for all numeric variables
par(mfrow = c(2, 3))

for (variable in names(analysis_data)[-1]) {
  boxplot(
    analysis_data[[variable]],
    main = paste("Boxplot of", variable),
    ylab = variable,
    col = "lightblue"
  )
}

par(mfrow = c(1, 1))


# Function to identify outliers using the 1.5 x IQR rule
find_outliers <- function(x) {
  first_quartile <- quantile(x, 0.25, na.rm = TRUE)
  third_quartile <- quantile(x, 0.75, na.rm = TRUE)
  iqr_value <- IQR(x, na.rm = TRUE)
  
  lower_limit <- first_quartile - 1.5 * iqr_value
  upper_limit <- third_quartile + 1.5 * iqr_value
  
  which(x < lower_limit | x > upper_limit)
}


# Identify outliers in each variable
outlier_results <- lapply(
  analysis_data[, -1],
  find_outliers
)

outlier_results


# Display the state names and values associated with the outliers
for (variable in names(outlier_results)) {
  
  positions <- outlier_results[[variable]]
  
  cat("\nOutliers for", variable, ":\n")
  
  if (length(positions) == 0) {
    cat("No outliers identified\n")
  } else {
    print(
      analysis_data[
        positions,
        c("State", variable),
        drop = FALSE
      ]
    )
  }
}


# ------------------------------------------------------------
# Optional: identify influential observations after fitting
# an initial regression model
# ------------------------------------------------------------

initial_model <- lm(
  Murder ~ Population + Illiteracy + Income + Frost,
  data = analysis_data
)

# Standard regression diagnostic charts
par(mfrow = c(2, 2))
plot(initial_model)
par(mfrow = c(1, 1))

# Cook's distance
cooks_values <- cooks.distance(initial_model)

plot(
  cooks_values,
  type = "h",
  main = "Cook's Distance",
  xlab = "Observation",
  ylab = "Cook's distance",
  lwd = 2
)

# Common screening cut-off: 4/n
cooks_cutoff <- 4 / nrow(analysis_data)
abline(h = cooks_cutoff, col = "red", lty = 2)

# States above the Cook's distance screening cut-off
influential_positions <- which(cooks_values > cooks_cutoff)

analysis_data[
  influential_positions,
  c("State", "Murder", "Population", "Illiteracy", "Income", "Frost")
]


# Important:
# Do not delete an observation merely because it appears outside
# a boxplot whisker. First check whether it is:
# 1. a data-entry error,
# 2. a genuine but unusual state, or
# 3. influential in the regression model.


# ------------------------------------------------------------
# 3c. Check normality using e1071 and qqnorm()
# ------------------------------------------------------------

# Install e1071 once if it is not already installed:
# install.packages("e1071")

library(e1071)


# Calculate skewness and kurtosis
normality_summary <- data.frame(
  Variable = names(analysis_data)[-1],
  Mean = sapply(analysis_data[, -1], mean, na.rm = TRUE),
  Standard_Deviation = sapply(
    analysis_data[, -1],
    sd,
    na.rm = TRUE
  ),
  Skewness = sapply(
    analysis_data[, -1],
    skewness,
    na.rm = TRUE,
    type = 2
  ),
  Kurtosis = sapply(
    analysis_data[, -1],
    kurtosis,
    na.rm = TRUE,
    type = 2
  ),
  Shapiro_P_Value = sapply(
    analysis_data[, -1],
    function(x) shapiro.test(x)$p.value
  )
)

normality_summary$Normal_At_0.05 <- ifelse(
  normality_summary$Shapiro_P_Value > 0.05,
  "Yes",
  "No"
)

normality_summary


# Produce histograms
par(mfrow = c(2, 3))

for (variable in names(analysis_data)[-1]) {
  hist(
    analysis_data[[variable]],
    main = paste("Histogram of", variable),
    xlab = variable,
    col = "lightblue",
    border = "white"
  )
}

par(mfrow = c(1, 1))


# Produce normal Q-Q plots
par(mfrow = c(2, 3))

for (variable in names(analysis_data)[-1]) {
  qqnorm(
    analysis_data[[variable]],
    main = paste("Q-Q Plot:", variable),
    pch = 19,
    col = "steelblue"
  )
  
  qqline(
    analysis_data[[variable]],
    col = "red",
    lwd = 2
  )
}

par(mfrow = c(1, 1))


# ------------------------------------------------------------
# Calculate the proportion of observations close to the
# theoretical normal Q-Q line
# ------------------------------------------------------------

normality_proportion <- function(x, tolerance = 0.10) {
  
  x <- na.omit(x)
  
  observed_standardised <- sort(as.numeric(scale(x)))
  
  theoretical_quantiles <- qnorm(
    ppoints(length(observed_standardised))
  )
  
  proportion_close <- mean(
    abs(observed_standardised - theoretical_quantiles) <= tolerance
  )
  
  return