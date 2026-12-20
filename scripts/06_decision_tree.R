
# Decision Tree Classification

library(party)
library(caret)

source("scripts/05_classification.R")

# 1. Train the Decision Tree
set.seed(42)

dt_model <- ctree(
  dropout ~ .,
  data = data.frame(X_train, dropout = y_train),
  controls = ctree_control(mincriterion = 0.95)
)

# 2. Plot the final tree
plot(dt_model, type = "simple")

# 3. Predict on the test set
dt_predictions <- predict(dt_model, newdata = X_test)

# 4. Evaluate the model
confusionMatrix(
  dt_predictions,
  y_test,
  positive = "Yes",
  mode = "prec_recall"
)
