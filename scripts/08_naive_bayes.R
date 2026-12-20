# Naive Bayes Classification
library(e1071)
source("scripts/05_classification.R")

# 1. Prepare training and testing data
train.data <- data.frame(X_train, dropout = y_train)
test.data <- data.frame(X_test, dropout = y_test)

# 2. Train the Naive Bayes model
Classifier <- naiveBayes(
  dropout ~ .,
  data = train.data
)

# 3. Predict on the test set
Output <- predict(Classifier, test.data)

# 4. Evaluate the model
Tab <- table(Output, test.data$dropout)

print(Tab)
