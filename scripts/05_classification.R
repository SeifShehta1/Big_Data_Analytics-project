# 1. Load the cleaned dataset
df <- read.csv("data/student_dropout_clean.csv", stringsAsFactors = TRUE)
df$dropout <- factor(df$dropout, levels = c("No", "Yes"))

# 2. Select features and target
features <- c(
  "age_at_enrollment", "gender", "program",
  "international", "first_generation",
  "high_school_gpa", "admission_score",
  "scholarship", "tuition_debt",
  "financial_aid_usd_k", "commute_km",
  "sem1_gpa", "sem1_credits_passed_pct",
  "attendance_pct", "study_hours_week",
  "part_time_job_hours", "lms_logins_week",
  "ai_tool_hours_week", "stress_index"
)

X <- df[, features]
y <- df$dropout

# 3. Split the data (80% training, 20% testing)
set.seed(42)

train_indices <- sample(1:nrow(df), size = floor(0.8 * nrow(df)))

X_train <- X[train_indices, ]
X_test <- X[-train_indices, ]

y_train <- y[train_indices]
y_test <- y[-train_indices]

# 4. Check the data
print("Training rows:")
print(nrow(X_train))

print("Testing rows:")
print(nrow(X_test))

print("Training data:")
print(table(y_train))

print("Testing data:")
print(table(y_test))