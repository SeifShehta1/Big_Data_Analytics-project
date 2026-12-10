# ---------- 0. Setup ----------
df <- read.csv("data/student_dropout_clean.csv", stringsAsFactors = TRUE)
df$dropout <- factor(df$dropout, levels = c("No", "Yes"))
if (!dir.exists("plots")) dir.create("plots")

dim(df)
str(df)
summary(df)

# colours used everywhere: No = blue, Yes = red
col_no  <- "steelblue"
col_yes <- "tomato"
col_dropout <- c(col_no, col_yes)

# helper: save a plot to plots/<name>.png 
save_plot <- function(name, expr, w = 900, h = 650) {
  png(file.path("plots", paste0(name, ".png")), width = w, height = h, res = 110)
  expr
  dev.off()
}

# helper: split a numeric variable by dropout
no  <- df[df$dropout == "No", ]
yes <- df[df$dropout == "Yes", ]

# ==============================================================
# 1. Target variable: how balanced is dropout?   (Pie + Barplot)
# ==============================================================
cnt <- table(df$dropout)
pct <- round(cnt / sum(cnt) * 100, 1)
lbls <- paste0(names(cnt), " ", pct, "%")

png("plots/eda_01_target_distribution.png", width = 1100, height = 550, res = 110)
par(mfrow = c(1, 2))
pie(cnt, labels = lbls, col = col_dropout, main = "Dropout (pie)")
bp <- barplot(cnt, col = col_dropout, main = "Dropout (counts)",
              ylab = "Number of students", ylim = c(0, max(cnt) * 1.12))
text(bp, cnt, labels = cnt, pos = 3)
dev.off()
# Observation: ~22% of students dropped out -> mild class imbalance, so
# accuracy alone will be misleading; Recall / F1 are needed later.

# ==============================================================
# 2. Distribution of key numeric variables   (Histogram + breaks)
# ==============================================================
png("plots/eda_02_histograms.png", width = 1200, height = 900, res = 110)
par(mfrow = c(2, 2))
hist(df$sem1_gpa, col = "lightblue", breaks = seq(0, 4, by = 0.2),
     xlab = "Semester 1 GPA", main = "Semester 1 GPA")
hist(df$attendance_pct, col = "lightgreen", breaks = seq(40, 100, by = 5),
     xlab = "Attendance (%)", main = "Attendance")
hist(df$study_hours_week, col = "khaki", breaks = 20,
     xlab = "Study hours per week", main = "Study hours per week")
hist(df$admission_score, col = "lightpink", breaks = seq(30, 100, by = 5),
     xlab = "Admission score", main = "Admission score")
dev.off()

# ==============================================================
# 3. Histogram + Density curve   (Density plot)
#    prob = TRUE so the histogram is on the same scale as density()
# ==============================================================
png("plots/eda_03_density_gpa_attendance.png", width = 1100, height = 500, res = 110)
par(mfrow = c(1, 2))

hist(df$sem1_gpa, prob = TRUE, col = "grey85", breaks = seq(0, 4, by = 0.2),
     xlab = "Semester 1 GPA", main = "Semester 1 GPA: histogram + density")
lines(density(df$sem1_gpa), col = "blue", lwd = 2)
lines(density(df$sem1_gpa, adjust = 2), lty = "dotted", col = "darkgreen", lwd = 2)
legend("topleft", legend = c("density", "smoother (adjust=2)"),
       col = c("blue", "darkgreen"), lty = c(1, 3), lwd = 2, cex = 0.8)

hist(df$attendance_pct, prob = TRUE, col = "grey85", breaks = seq(40, 100, by = 5),
     xlab = "Attendance (%)", main = "Attendance: histogram + density")
lines(density(df$attendance_pct), col = "blue", lwd = 2)
dev.off()

# ==============================================================
# 4. Density of the same variable for the two groups (Density)
#    Shows directly whether the groups are different.
# ==============================================================
png("plots/eda_04_density_by_dropout.png", width = 1200, height = 900, res = 110)
par(mfrow = c(2, 2))
vars4 <- c("sem1_gpa", "attendance_pct", "study_hours_week", "sem1_credits_passed_pct")
labs4 <- c("Semester 1 GPA", "Attendance (%)", "Study hours per week",
           "Semester 1 credits passed (%)")
for (i in seq_along(vars4)) {
  d0 <- density(no[[vars4[i]]]); d1 <- density(yes[[vars4[i]]])
  plot(d0, col = col_no, lwd = 2, main = labs4[i], xlab = labs4[i],
       ylim = c(0, max(d0$y, d1$y)))
  lines(d1, col = col_yes, lwd = 2)
  legend("topright", legend = c("No dropout", "Dropout"),
         col = col_dropout, lwd = 2, cex = 0.8)
}
dev.off()

# ==============================================================
# 5. Boxplots by dropout + rug   (Boxplot)
#    Median, quartiles and outliers (1.5 * IQR rule)
# ==============================================================
png("plots/eda_05_boxplots_by_dropout.png", width = 1300, height = 900, res = 110)
par(mfrow = c(2, 3))
boxplot(sem1_gpa ~ dropout, data = df, col = col_dropout,
        main = "Semester 1 GPA", xlab = "Dropout", ylab = "GPA")
boxplot(attendance_pct ~ dropout, data = df, col = col_dropout,
        main = "Attendance (%)", xlab = "Dropout", ylab = "%")
boxplot(study_hours_week ~ dropout, data = df, col = col_dropout,
        main = "Study hours / week", xlab = "Dropout", ylab = "Hours")
boxplot(part_time_job_hours ~ dropout, data = df, col = col_dropout,
        main = "Part-time job hours / week", xlab = "Dropout", ylab = "Hours")
boxplot(stress_index ~ dropout, data = df, col = col_dropout,
        main = "Stress index", xlab = "Dropout", ylab = "Index (1-10)")
boxplot(lms_logins_week ~ dropout, data = df, col = col_dropout,
        main = "LMS logins / week", xlab = "Dropout", ylab = "Logins")
dev.off()

# Single boxplot with rug. outliers of commute distance
png("plots/eda_06_boxplot_commute_rug.png", width = 700, height = 650, res = 110)
boxplot(df$commute_km, col = "orange", ylab = "Commute distance (km)",
        main = "Commute distance: boxplot with rug")
rug(df$commute_km, side = 2)
dev.off()
# Observation: commute_km is strongly right-skewed with many outliers above
# the upper whisker. They are valid long commutes, so we keep them.

# ==============================================================
# 6. Dropout rate per category   (Barplot with aggregate)
#    Dropout rate = mean of (dropout == "Yes") per group
# ==============================================================
df$dropout_num <- as.numeric(df$dropout == "Yes")

rate_by <- function(col) {
  a <- aggregate(df$dropout_num, list(df[[col]]), mean)
  names(a) <- c("group", "rate")
  a$rate <- a$rate * 100
  a
}

# 6a. By program (8 groups)  -> dotchart 
r_prog <- rate_by("program")
r_prog <- r_prog[order(r_prog$rate), ]
png("plots/eda_07_dropout_rate_by_program.png", width = 900, height = 600, res = 110)
par(mar = c(5, 11, 4, 2))
dotchart(r_prog$rate, labels = r_prog$group, pch = 19, col = "tomato",
         xlab = "Dropout rate (%)", main = "Dropout rate by program",
         xlim = c(0, 30))
abline(v = mean(df$dropout_num) * 100, lty = 2, col = "grey40")
mtext("dashed line = overall rate", side = 3, line = 0, cex = 0.8)
dev.off()

# 6b. Binary / categorical variables -> barplots
png("plots/eda_08_dropout_rate_by_group.png", width = 1300, height = 900, res = 110)
par(mfrow = c(2, 3))
for (v in c("scholarship", "tuition_debt", "first_generation",
            "international", "gender")) {
  r <- rate_by(v)
  b <- barplot(r$rate, names.arg = r$group, col = "tomato",
               ylim = c(0, 40), ylab = "Dropout rate (%)",
               main = paste("Dropout rate by", v))
  text(b, r$rate, labels = paste0(round(r$rate, 1), "%"), pos = 3, cex = 0.9)
}
dev.off()

# 6c. Grouped barplot (matrix + beside = TRUE)
tab <- table(df$scholarship, df$dropout)
rownames(tab) <- c("No scholarship", "Scholarship")
png("plots/eda_09_scholarship_vs_dropout_grouped.png", width = 800, height = 600, res = 110)
barplot(t(tab), beside = TRUE, col = col_dropout, legend = TRUE,
        main = "Scholarship vs dropout (counts)", ylab = "Students")
dev.off()

# ==============================================================
# 7. Scatter plots (plot with pch / col / cex)
#    Hexbin for the overplotted version 
# ==============================================================
set.seed(1)
idx <- sample(nrow(df), 3000)          # sample to reduce overplotting
s <- df[idx, ]

png("plots/eda_10_scatter_gpa_attendance.png", width = 1100, height = 550, res = 110)
par(mfrow = c(1, 2))
plot(s$attendance_pct, s$sem1_gpa, pch = 19, cex = 0.5,
     col = ifelse(s$dropout == "Yes", col_yes, col_no),
     xlab = "Attendance (%)", ylab = "Semester 1 GPA",
     main = "GPA vs attendance (3000 students)")
legend("bottomright", legend = c("No dropout", "Dropout"),
       col = col_dropout, pch = 19, cex = 0.8)
plot(s$study_hours_week, s$sem1_gpa, pch = 19, cex = 0.5,
     col = ifelse(s$dropout == "Yes", col_yes, col_no),
     xlab = "Study hours per week", ylab = "Semester 1 GPA",
     main = "GPA vs study hours (3000 students)")
dev.off()

# Hexbin (needs the 'hexbin' package; skipped automatically if missing)
if (requireNamespace("hexbin", quietly = TRUE)) {
  library(hexbin)
  hb <- hexbin(df$attendance_pct, df$sem1_gpa, xbins = 30)
  png("plots/eda_11_hexbin_gpa_attendance.png", width = 800, height = 650, res = 110)
  plot(hb, xlab = "Attendance (%)", ylab = "Semester 1 GPA",
       main = "Hexbin: GPA vs attendance (all 12000)")
  dev.off()
} else {
  message("Package 'hexbin' not installed -> run install.packages('hexbin') to get eda_11")
}

# ==============================================================
# 8. Scatterplot matrix   (pairs())
# ==============================================================
png("plots/eda_12_pairs.png", width = 1200, height = 1200, res = 110)
pairs(s[, c("attendance_pct", "study_hours_week", "sem1_gpa",
            "sem1_credits_passed_pct", "stress_index")],
      col = ifelse(s$dropout == "Yes", col_yes, col_no), pch = 19, cex = 0.4,
      main = "Scatterplot matrix (red = dropout)")
dev.off()

# ==============================================================
# 9. Correlation with dropout (numeric view of the same story)
#    final_gpa is shown for completeness but it is an OUTCOME column:
#    it must NOT be used as a feature.
# ==============================================================
num <- df[, sapply(df, is.numeric)]
cor_target <- sort(cor(num)[, "dropout_num"], decreasing = FALSE)
cor_target <- cor_target[names(cor_target) != "dropout_num"]
print(round(cor_target, 2))

png("plots/eda_13_correlation_with_dropout.png", width = 1000, height = 750, res = 110)
par(mar = c(5, 12, 4, 2))
barplot(cor_target, horiz = TRUE, las = 1, cex.names = 0.75,
        col = ifelse(cor_target < 0, col_no, col_yes),
        xlab = "Correlation with dropout (1 = dropout)",
        main = "Correlation of each numeric variable with dropout")
abline(v = 0)
dev.off()

# Correlation matrix of the main academic variables
print(round(cor(df[, c("high_school_gpa", "admission_score", "attendance_pct",
                       "study_hours_week", "sem1_gpa", "sem1_credits_passed_pct",
                       "sem2_gpa")]), 2))

# ==============================================================
# 10. Skewness check on the outcome column 
# ==============================================================
png("plots/eda_14_final_gpa.png", width = 1000, height = 500, res = 110)
par(mfrow = c(1, 2))
hist(df$final_gpa, col = "lightblue", xlab = "Final GPA", main = "Final GPA")
hist(df$commute_km, col = "orange", xlab = "Commute (km)", main = "Commute distance (right-skewed)")
dev.off()

# ==============================================================
# 11. Numbers to quote in the documentation
# ==============================================================
cat("\nMean per group (No vs Yes):\n")
vars <- c("sem1_gpa", "attendance_pct", "study_hours_week",
          "part_time_job_hours", "stress_index", "lms_logins_week",
          "sem1_credits_passed_pct", "admission_score", "high_school_gpa")
means <- aggregate(df[, vars], list(dropout = df$dropout), mean)
means[, vars] <- round(means[, vars], 2)
print(means)

show_rate <- function(r) { r$rate <- round(r$rate, 1); print(r) }
cat("\nDropout rate (%) by program:\n");      show_rate(r_prog)
cat("\nDropout rate (%) by scholarship:\n");  show_rate(rate_by("scholarship"))
cat("\nDropout rate (%) by tuition_debt:\n"); show_rate(rate_by("tuition_debt"))

cat("\nAll plots saved in the 'plots/' folder.\n")
