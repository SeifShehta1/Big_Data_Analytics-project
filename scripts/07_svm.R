
# SVM Classification

library(e1071)
library(caret)

source("scripts/05_classification.R")

# 1. Train the SVM model
set.seed(42)

svm_model <- svm(
  dropout ~ .,
  data = data.frame(X_train, dropout = y_train),
  type = "C-classification",
  kernel = "radial",
  scale = TRUE
)

# 2. Predict on the test set
svm_predictions <- predict(svm_model, newdata = X_test)

# 3. Evaluate the model
confusionMatrix(
  svm_predictions,
  y_test,
  positive = "Yes",
  mode = "prec_recall"
)
