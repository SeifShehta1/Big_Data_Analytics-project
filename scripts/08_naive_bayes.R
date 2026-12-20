
# Naive Bayes Classification

library(e1071)
library(caret)

source("scripts/05_classification.R")

# 1. Train the Naive Bayes model
set.seed(42)

nb_model <- naiveBayes(
  dropout ~ .,
  data = data.frame(X_train, dropout = y_train)
)

# 2. Predict on the test set
nb_predictions <- predict(nb_model, newdata = X_test)

# 3. Evaluate the model
confusionMatrix(
  nb_predictions,
  y_test,
  positive = "Yes",
  mode = "prec_recall"
)
