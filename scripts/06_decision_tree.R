# Decision Tree Classification
library(party)
library(caret)

source("scripts/05_classification.R")

# 1. Train with 5-fold cross-validation
set.seed(42)
dt_model <- train(
  x = X_train, y = y_train,
  method = "ctree",
  trControl = trainControl(method = "cv", number = 5),
  tuneGrid = data.frame(mincriterion = 0.95)
)
print(dt_model)   # cross-validation accuracy

# 2. Plot the final tree
plot(dt_model$finalModel, type = "simple")

# 3. Evaluate on the test set
dt_predictions <- predict(dt_model, newdata = X_test)

confusionMatrix(dt_predictions, y_test,
                positive = "Yes", mode = "prec_recall")