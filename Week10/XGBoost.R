install.packages("xgboost")
install.packages("caret")

library(xgboost)
library(caret)

student_data <- read.csv("C:/Users/Vini.Vijayan/Downloads/student_performance_xgboost.csv")

# View dataset
View(student_data)

# Examine structure
str(student_data)

# Summary statistics
summary(student_data)

# Check pass/fail distribution
table(student_data$Pass)

# Proportion of students who passed or failed
prop.table(table(student_data$Pass))


# Convert Pass into a categorical variable

student_data$Pass <- as.factor(student_data$Pass)

# Check factor levels
levels(student_data$Pass)

#Split the dataset into training and testing sets
set.seed(2)

# Create training index
train_index <- createDataPartition(
  student_data$Pass,
  p = 0.70,
  list = FALSE
)

# Split dataset
train_data <- student_data[train_index, ]
test_data <- student_data[-train_index, ]

# Check dataset sizes
nrow(train_data)
nrow(test_data)

# Check class distribution
table(train_data$Pass)
table(test_data$Pass)

#XGBoost requires the predictor variables to be supplied as a numeric matrix.
# Select independent variables
X_train <- as.matrix(
  train_data[, c("Study_Hours",
                 "Attendance",
                 "Previous_Score")]
)

X_test <- as.matrix(
  test_data[, c("Study_Hours",
                "Attendance",
                "Previous_Score")]
)

# Extract target variable as numeric
y_train <- as.numeric(as.character(train_data$Pass))
y_test <- as.numeric(as.character(test_data$Pass))

# Create XGBoost data matrices
dtrain <- xgb.DMatrix(
  data = X_train,
  label = y_train
)

dtest <- xgb.DMatrix(
  data = X_test,
  label = y_test
)

#Build the XGBoost model
params <- list(
  objective = "binary:logistic",
  eval_metric = "logloss",
  max_depth = 3,
  eta = 0.1,
  subsample = 0.8,
  colsample_bytree = 0.8
)

# Train XGBoost model
#objective -->	Binary classification
#eval_metric -->	Logarithmic loss
#max_depth = 3	Maximum depth of each tree
#eta = 0.1	Learning rate
#subsample = 0.8	Uses 80% of training observations per boosting round
#colsample_bytree = 0.8	Uses 80% of predictor variables per tree
#nrounds = 100	Builds 100 boosting rounds

set.seed(1)

model_XGBoost <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 100,
  verbose = 0
)

# Display model information
print(model_XGBoost)



#Make predictions
#XGBoost produces probabilities between 0 and 1 for binary classification.

# Predict probabilities
predicted_prob <- predict(
  model_XGBoost,
  dtest
)

# Convert probabilities into classes
predicted_class <- ifelse(
  predicted_prob >= 0.5,
  1,
  0
)

# Compare actual and predicted results
results <- data.frame(
  Actual = y_test,
  Predicted = predicted_class,
  Probability = predicted_prob
)


print(results)


# Convert predictions and actual values into factors
predictions <- factor(
  predicted_class,
  levels = c(0, 1)
)


actual <- factor(
  y_test,
  levels = c(0, 1)
)

#Evaluate model performance
conf_matrix <- confusionMatrix(
  data = predictions,
  reference = actual,
  positive = "1"
)

print(conf_matrix)

#Accuracy
accuracy <- conf_matrix$overall["Accuracy"]

print(paste(
  "XGBoost Accuracy:",
  round(accuracy * 100, 2),
  "%"
))


# Calculate variable importance
importance <- xgb.importance(
  feature_names = colnames(X_train),
  model = model_XGBoost
)

# Display variable importance
print(importance)

# Visualise variable importance
windows(20,10)
xgb.plot.importance(
  importance_matrix = importance,
  main = "XGBoost - Variable Importance"
)

#Predict the outcome for a new student
# Create new student record
new_student <- data.frame(
  Study_Hours = 7,
  Attendance = 85,
  Previous_Score = 70
)

# Convert to matrix
new_student_matrix <- as.matrix(new_student)

# Create XGBoost matrix
new_student_data <- xgb.DMatrix(
  data = new_student_matrix
)

# Predict probability
new_probability <- predict(
  model_XGBoost,
  new_student_data
)

# Predict class
new_class <- ifelse(
  new_probability >= 0.5,
  1,
  0
)

print(new_probability)
print(new_class)





















