# ---------- 1. Load the data ----------
data <- read.csv("data/student_dropout.csv", na.strings = "",
                 header = TRUE, stringsAsFactors = FALSE)

# ---------- 2. Understand the structure ----------
print(dim(data))
print(names(data))
str(data)
head(data)
summary(data)

# ---------- 3. Missing values ----------
na_per_col <- colSums(is.na(data))
print(na_per_col)
cat("Total NA values:", sum(na_per_col), "\n")

# ---------- 4. Duplicates ----------
cat("Duplicated student_id :", sum(duplicated(data$student_id)), "\n")
cat("Fully duplicated rows :", sum(duplicated(data)), "\n")

# ---------- 5. Consistency of categorical columns ----------
data$gender  <- trimws(data$gender)
data$program <- trimws(data$program)

print(table(data$gender,  useNA = "ifany"))
print(table(data$program, useNA = "ifany"))
print(table(data$dropout, useNA = "ifany"))

# binary columns must contain only 0 / 1 (excluding NA)
binary_cols <- c("international", "first_generation", "scholarship",
                 "tuition_debt", "dropout")
for (col in binary_cols) {
  non_na <- data[[col]][!is.na(data[[col]])]
  bad <- sum(!(non_na %in% c(0, 1)))
  cat(sprintf("%-18s non 0/1 values: %d\n", col, bad))
}

# ---------- 6. Invalid / unreasonable values ----------
ranges <- list(
  age_at_enrollment       = c(15, 80),
  high_school_gpa         = c(1.5, 4.0),
  admission_score         = c(30, 100),
  attendance_pct          = c(0, 100),
  study_hours_week        = c(0, 168),
  part_time_job_hours     = c(0, 168),
  lms_logins_week         = c(0, Inf),
  ai_tool_hours_week      = c(0, 168),
  stress_index            = c(1, 10),
  commute_km              = c(0, Inf),
  financial_aid_usd_k     = c(0, Inf),
  sem1_gpa                = c(0, 4.0),
  sem1_credits_passed_pct = c(0, 100),
  sem2_gpa                = c(0, 4.0),
  final_gpa               = c(0, 4.0)
)

cat("\nOut-of-range check:\n")
for (col in names(ranges)) {
  if (!is.numeric(data[[col]])) {
    cat(sprintf("%-26s is not numeric\n", col))
    next
  }
  r <- ranges[[col]]
  n_bad <- sum(data[[col]] < r[1] | data[[col]] > r[2], na.rm = TRUE)
  cat(sprintf("%-26s [%s, %s]  out of range: %d\n",
              col, r[1], r[2], n_bad))
}

# ---------- 7. Outliers (IQR rule, same as boxplot) ----------
num_cols <- names(data)[sapply(data, is.numeric)]
num_cols <- setdiff(num_cols, c(binary_cols, "student_id"))

outlier_report <- data.frame(
  variable = num_cols,
  n_outliers = sapply(num_cols, function(col) {
    length(boxplot.stats(data[[col]])$out)
  }),
  row.names = NULL
)
outlier_report$pct <- round(100 * outlier_report$n_outliers / nrow(data), 2)
print(outlier_report)

# ---------- 8. Apply cleaning ----------
clean <- data

# 8.1 Fix invalid values
#for (col in c("age_at_enrollment", "study_hours_week",
#              "part_time_job_hours", "commute_km")) {
# if (is.numeric(clean[[col]])) {
#    idx <- !is.na(clean[[col]]) & clean[[col]] < 0
 #   clean[[col]][idx] <- abs(clean[[col]][idx])
  #}
#}

#if (is.numeric(clean$attendance_pct)) {
# idx <- !is.na(clean$attendance_pct) & clean$attendance_pct > 100
# clean$attendance_pct[idx] <- 100
#}

#if (is.numeric(clean$sem1_credits_passed_pct)) {
# idx <- !is.na(clean$sem1_credits_passed_pct) & clean$sem1_credits_passed_pct > 100
# clean$sem1_credits_passed_pct[idx] <- 100
#}

# 8.2 Missing values
# (col in names(clean)) {
#  if (anyNA(clean[[col]])) {
#    if (is.numeric(clean[[col]])) {
#      clean[[col]][is.na(clean[[col]])] <- median(clean[[col]], na.rm = TRUE)
#    } else {
#     tbl <- table(clean[[col]], useNA = "no")
#      if (length(tbl) > 0) {
#        mode_val <- names(which.max(tbl))
#        clean[[col]][is.na(clean[[col]])] <- mode_val
#      }
#    }
#  }
#}

# 8.3 Remove duplicate rows
#clean <- clean[!duplicated(clean), ]

# 8.4 Drop the identifier
clean$student_id <- NULL

# 8.5 Make the target readable
clean$dropout <- factor(clean$dropout, levels = c(0, 1),
                        labels = c("No", "Yes"))

# 8.6 Convert text columns to factors
clean$gender  <- as.factor(clean$gender)
clean$program <- as.factor(clean$program)

# ---------- 9. Verify the result ----------
dim(clean)
str(clean)
cat("Remaining NA:", sum(is.na(clean)), "\n")
cat("\nDropout distribution:\n")
print(table(clean$dropout))
print(round(prop.table(table(clean$dropout)) * 100, 2))

# ---------- 10. Save ----------
if (!dir.exists("data")) {
  dir.create("data", recursive = TRUE)
}
write.csv(clean, "data/student_dropout_clean.csv", row.names = FALSE)
cat("\nSaved: data/student_dropout_clean.csv\n")

