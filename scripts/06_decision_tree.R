# Decision Tree Classification
library(party)
source("scripts/05_classification.R")

# 1. Train and test data
train.data <- data.frame(X_train, dropout = y_train)
test.data <- data.frame(X_test, dropout = y_test)

# 2. Train the Decision Tree
dt_model <- ctree(
  dropout ~ .,
  data = train.data
)

# 3. Plot the tree
#plot(dt_model, type = "simple")

# 4. Predict on the test set
dt_predictions <- predict(dt_model, newdata = test.data)

# 5. Evaluate the model
table(dt_predictions, test.data$dropout)