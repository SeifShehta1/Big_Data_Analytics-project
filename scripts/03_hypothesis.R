data <- read.csv(
  "data/student_dropout_clean.csv",
  stringsAsFactors = FALSE,
  na.strings = ""
)

required_columns <- c("dropout", "sem1_gpa", "program")
missing_columns <- setdiff(required_columns, names(data))
if (length(missing_columns) > 0) {
  stop(
    "Missing required columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

data$dropout <- factor(data$dropout, levels = c("No", "Yes"))
data$program <- factor(data$program)

if (anyNA(data$dropout) || anyNA(data$sem1_gpa) || anyNA(data$program)) {
  stop("The hypothesis tests require complete dropout, GPA, and program values.")
}

alpha <- 0.05

# -------------------------------------------------------------------
# Test 1: Welch t-test for two dropout groups
# -------------------------------------------------------------------
# H0: mean GPA (No dropout) = mean GPA (Dropout)
# H1: mean GPA (No dropout) != mean GPA (Dropout)

gpa_no_dropout <- data$sem1_gpa[data$dropout == "No"]
gpa_dropout <- data$sem1_gpa[data$dropout == "Yes"]

welch_test <- t.test(
  gpa_no_dropout,
  gpa_dropout,
  alternative = "two.sided",
  var.equal = FALSE,
  conf.level = 1 - alpha
)

cat("\n=== Test 1: Welch t-test ===\n")
cat(sprintf("No dropout: n = %d, mean GPA = %.3f\n",
            length(gpa_no_dropout), mean(gpa_no_dropout)))
cat(sprintf("Dropout:    n = %d, mean GPA = %.3f\n",
            length(gpa_dropout), mean(gpa_dropout)))
cat(sprintf(
  "Welch t-test: t = %.3f, df = %.1f, p-value = %.4g\n",
  welch_test$statistic,
  welch_test$parameter,
  welch_test$p.value
))
cat(sprintf(
  "95%% confidence interval: [%.3f, %.3f]\n",
  welch_test$conf.int[1],
  welch_test$conf.int[2]
))

if (welch_test$p.value < alpha) {
  cat("Decision: Reject H0. Mean Semester 1 GPA differs between groups.\n")
} else {
  cat("Decision: Do not reject H0. No significant mean difference was found.\n")
}

# -------------------------------------------------------------------
# Test 2: Wilcoxon rank-sum test for two dropout groups
# -------------------------------------------------------------------
# H0: The GPA distributions have the same location.
# H1: The GPA distributions have different locations.

wilcoxon_test <- wilcox.test(
  gpa_no_dropout,
  gpa_dropout,
  alternative = "two.sided",
  exact = FALSE
)

cat("\n=== Test 2: Wilcoxon rank-sum test ===\n")
cat(sprintf(
  "Wilcoxon test: W = %.3f, p-value = %.4g\n",
  wilcoxon_test$statistic,
  wilcoxon_test$p.value
))

if (wilcoxon_test$p.value < alpha) {
  cat("Decision: Reject H0. GPA locations differ between dropout groups.\n")
} else {
  cat("Decision: Do not reject H0. No significant location difference was found.\n")
}

# -------------------------------------------------------------------
# Test 3: One-way ANOVA for Semester 1 GPA across programs
# -------------------------------------------------------------------
# H0: All program means are equal.
# H1: At least one program mean differs.

anova_model <- aov(sem1_gpa ~ program, data = data)
anova_summary <- summary(anova_model)
anova_f_value <- anova_summary[[1]][["F value"]][1]
anova_p_value <- anova_summary[[1]][["Pr(>F)"]][1]

cat("\n=== Test 3: One-way ANOVA ===\n")
cat("Mean Semester 1 GPA by program:\n")
program_means <- aggregate(
  sem1_gpa ~ program,
  data = data,
  FUN = function(x) round(mean(x), 3)
)
print(program_means, row.names = FALSE)
print(anova_summary)
cat(sprintf(
  "ANOVA: F = %.3f, p-value = %.4g\n",
  anova_f_value,
  anova_p_value
))

if (anova_p_value < alpha) {
  cat("Decision: Reject H0. At least one program mean differs.\n")
  cat("\nTukey's HSD pairwise comparisons:\n")
  print(TukeyHSD(anova_model))
} else {
  cat("Decision: Do not reject H0. No significant difference between program means was found.\n")
}

cat(sprintf(
  "\nSignificance level: alpha = %.2f. If p < alpha, reject H0.\n",
  alpha
))

