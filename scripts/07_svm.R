# SVM Classification
library(e1071)
source("scripts/05_classification.R")

# 1. Prepare training and testing data
train.data <- data.frame(X_train, dropout = y_train)
test.data <- data.frame(X_test, dropout = y_test)

# 2. Train the SVM model
svm_model <- svm(
  dropout ~ .,
  data = train.data,
  kernel = "radial"
)

# 3. Predict on the test set
svm_predictions <- predict(svm_model, test.data)

# 4. Evaluate the model
tab <- table(
  Predicted = svm_predictions,
  Actual = test.data$dropout
)

print(tab)