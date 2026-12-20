# Decision Tree Classification
library(party)
source("scripts/05_classification.R")

# 1. Train and test data
train.data <- data.frame(X_train, dropout = y_train)
test.data <- data.frame(X_test, dropout = y_test)

# 2. Train the Decision Tree
dt_model <- ctree(
  dropout ~ age_at_enrollment + gender + program +
    international + first_generation +
    high_school_gpa + admission_score +
    scholarship + tuition_debt +
    financial_aid_usd_k + commute_km +
    sem1_gpa + sem1_credits_passed_pct +
    attendance_pct + study_hours_week +
    part_time_job_hours + lms_logins_week +
    ai_tool_hours_week + stress_index,
  data = train.data
)

# 3. Plot the tree
plot(dt_model, type = "simple")

# 4. Predict on the test set
dt_predictions <- predict(dt_model, newdata = test.data)

# 5. Evaluate the model
table(dt_predictions, test.data$dropout)