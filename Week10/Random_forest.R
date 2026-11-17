install.packages("randomForest")
install.packages("caret")

library(randomForest)
library(caret)

student_data <- read.csv("C:/Users/Vini.Vijayan/Downloads/student_performance_random_forest.csv")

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

#Random Forest classification requires the target variable to be a factor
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

#Build the Random Forest model
set.seed(2)



#ntree = 500 ->	Build 500 decision trees
#mtry = 2 -->	Consider 2 randomly selected predictors at each split
#importance = TRUE -->	Calculate variable importance
# Build Random Forest model
model_random_forest <- randomForest(
  Pass ~ Study_Hours + Attendance + Previous_Score,
  data = train_data,
  ntree = 500,
  mtry = 2,
  importance = TRUE
)

# Display model results
print(model_random_forest)

# Predict using testing dataset
predictions <- predict(
  model_random_forest,
  newdata = test_data,
  type = "class"
)

# Compare actual and predicted values
results <- data.frame(
  Actual = test_data$Pass,
  Predicted = predictions
)

print(results)

# Generate confusion matrix
conf_matrix <- confusionMatrix(
  data = predictions,
  reference = test_data$Pass,
  positive = "1"
)

print(conf_matrix)

#Accuracy
accuracy <- conf_matrix$overall["Accuracy"]

print(paste(
  "Random Forest Accuracy:",
  round(accuracy * 100, 2),
  "%"
))
