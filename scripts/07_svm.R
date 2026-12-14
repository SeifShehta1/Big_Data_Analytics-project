
# SVM Classification

library(caret)
library(kernlab)

source("scripts/05_classification.R")

# 1. Train with 5-fold cross-validation
set.seed(42)

svm_model <- train(
  dropout ~ .,
  data = data.frame(X_train, dropout = y_train),
  method = "svmRadial",
  trControl = trainControl(method = "cv", number = 5),
  metric = "Accuracy",
  tuneLength = 3,
  preProcess = c("center", "scale")
)

print(svm_model)

# 2. Evaluate on the test set
svm_predictions <- predict(svm_model, newdata = X_test)

confusionMatrix(
  svm_predictions,
  y_test,
  positive = "Yes",
  mode = "prec_recall"
)
