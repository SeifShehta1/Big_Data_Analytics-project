
# Naive Bayes Classification

library(caret)
library(naivebayes)

source("scripts/05_classification.R")

# 1. Train with 5-fold cross-validation
set.seed(42)

nb_model <- train(
  dropout ~ .,
  data = data.frame(X_train, dropout = y_train),
  method = "naive_bayes",
  trControl = trainControl(method = "cv", number = 5),
  metric = "Accuracy",
  tuneLength = 3
)

print(nb_model)

# 2. Evaluate on the test set
nb_predictions <- predict(nb_model, newdata = X_test)

confusionMatrix(
  nb_predictions,
  y_test,
  positive = "Yes",
  mode = "prec_recall"
)
