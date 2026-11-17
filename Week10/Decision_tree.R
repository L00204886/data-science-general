install.packages("rpart")
install.packages("rpart.plot")
install.packages("caret")

library(rpart)
library(rpart.plot)
library(caret)

# Import dataset
student_data <- read.csv("C:/Users/Vini.Vijayan/Downloads/student_performance_decision_tree.csv")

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

# Check class distribution
table(train_data$Pass)
table(test_data$Pass)


#Pass is the target variable.
#The remaining three variables are predictors.
#method = "class" specifies classification.
#minsplit = 5 specifies the minimum number of observations required in a node before attempting a split.
#cp = 0.01 controls the complexity of the tree


# Build decision tree model
model_decision_tree <- rpart(
  Pass ~ Study_Hours + Attendance + Previous_Score,
  data = train_data,
  method = "class",
  control = rpart.control(
    minsplit = 5,
    cp = 0.01
  )
)

# Display model details
print(model_decision_tree)

#Visualise the Decision Tree
windows(20,10)
rpart.plot(
  model_decision_tree,
  type = 3,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Student Performance - Decision Tree"
)


# Predict student performance
predictions <- predict(
  model_decision_tree,
  newdata = test_data,
  type = "class"
)

# Compare actual and predicted values
results <- data.frame(
  Actual = test_data$Pass,
  Predicted = predictions
)

print(results)


# Ensure both variables have identical factor levels
predictions <- factor(predictions, levels = c("0", "1"))

test_data$Pass <- factor(
  test_data$Pass,
  levels = c("0", "1")
)
levels(predictions)
levels(test_data$Pass)

# Confusion matrix
conf_matrix <- confusionMatrix(
  predictions,
  test_data$Pass,
  positive = "1"
)

print(conf_matrix)

#Accuracy
accuracy <- conf_matrix$overall["Accuracy"]

print(paste(
  "Model Accuracy:",
  round(accuracy * 100, 2),
  "%"
))

#Identify the most important variables
# Variable importance
model_decision_tree$variable.importance

# Visualise variable importance
barplot(
  model_decision_tree$variable.importance,
  main = "Variable Importance",
  xlab = "Predictor Variables",
  ylab = "Importance Score",
  col = "lightblue"
)
#Predict performance for a new student
# Create a new student record
new_student <- data.frame(
  Study_Hours = 8,
  Attendance = 85,
  Previous_Score = 70
)

# Predict outcome
new_prediction <- predict(
  model_decision_tree,
  newdata = new_student,
  type = "class"
)

# Predict probability
new_probability <- predict(
  model_decision_tree,
  newdata = new_student,
  type = "prob"
)

print(new_prediction)
print(new_probability)
