# Read the dataset
student_data <- read.csv("C:/Users/Vini.Vijayan/Downloads/student_performance.csv")

# Display the dataset
View(student_data)

# Check the structure
str(student_data)

# Summary statistics
summary(student_data)

table(student_data$Pass)

# Proportion of students who passed or failed
prop.table(table(student_data$Pass))
set.seed(123)

# Randomly select 70% for training
set.seed(1)
nrow(student_data)

no_of_records <- sample(1:nrow(student_data), 0.7 * nrow (student_data))

str(no_of_records)


# model training data
train_data <-   student_data[ no_of_records,]
train_data
nrow(train_data)

# test data
test_data <- student_data[-no_of_records,]
test_data
nrow(test_data)

#Pass is the dependent variable.
#Study_Hours, Attendance and Previous_Score are independent variables.
#family = binomial specifies binary logistic regression.

# Build logistic regression model
model_1 <- glm(
  Pass ~ Study_Hours + Attendance + Previous_Score,
  data = train_data,
  family = binomial
)

# Display model results
summary(model_1)



predicted_performance <- predict(
  model_1,
  newdata = test_data,
  type = "response"
)

# Display predicted probabilities
predicted_performance

predicted_class <- ifelse(predicted_performance >= 0.5, 1, 0)

# Compare actual and predicted results
results <- data.frame(
  Actual = test_data$Pass,
  Predicted = predicted_class,
  Probability = predicted_performance
)

print(results)


# Create confusion matrix
conf_matrix <- table(
  Actual = test_data$Pass,
  Predicted = predicted_class
)

print(conf_matrix)

# Calculate accuracy
accuracy <- sum(diag(conf_matrix)) / sum(conf_matrix)

print(paste("Model Accuracy:", round(accuracy * 100, 2), "%"))
