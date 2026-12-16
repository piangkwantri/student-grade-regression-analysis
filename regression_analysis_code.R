## =====================================================================
## Final Project: Regression Analysis Report
## Dataset: Grade Prediction Based on Socioeconomic Factors (Kaggle)
## =====================================================================

## ---- part0-setup ----------------------------------------------------
library(readr)


## ---- part1-import ---------------------------------------------------
df <- read_csv("student_grade_ses_dataset.csv")
df <- as.data.frame(df)

dim(df)
head(df)
str(df)
summary(df)


## ---- part2-eda-outliers ---------------------------------------------
num_vars <- c("final_grade_pct", "previous_year_grade_pct", 
              "attendance_rate_pct", "study_hours_per_week", 
              "parental_involvement_score", "distance_to_school_km", "age")

df_clean <- na.omit(df[, num_vars])

# จำนวนข้อมูลสำหรับ Section 2 (12,025 / 882 / 11,143)
c(n_total = nrow(df), n_clean = nrow(df_clean), n_dropped = nrow(df) - nrow(df_clean))

pairs(df_clean[, num_vars], pch = 19, col = "grey30")

par(mfrow = c(1, 3))
boxplot(df_clean$final_grade_pct,      main = "Final Grade (%)")
boxplot(df_clean$attendance_rate_pct,  main = "Attendance Rate (%)")
boxplot(df_clean$study_hours_per_week, main = "Study Hours / Week")
par(mfrow = c(1, 1))

boxplot.stats(df_clean$attendance_rate_pct)$out
boxplot.stats(df_clean$study_hours_per_week)$out

round(cor(df_clean[, num_vars]), 3)


## ---- part3-slr ------------------------------------------------------
slr <- lm(final_grade_pct ~ previous_year_grade_pct, data = df_clean)
summary(slr)

plot(final_grade_pct ~ previous_year_grade_pct, data = df_clean, pch = 19,
     xlab = "Previous Year Grade (%)", ylab = "Final Grade (%)")
abline(slr, col = "red", lwd = 2)

confint(slr)
anova(slr)

new_student <- data.frame(previous_year_grade_pct = 75)
predict(slr, new_student, interval = "confidence")
predict(slr, new_student, interval = "prediction")


## ---- part4-mlr ------------------------------------------------------
mlr <- lm(final_grade_pct ~ previous_year_grade_pct + attendance_rate_pct + 
            study_hours_per_week + parental_involvement_score, data = df_clean)
summary(mlr)
confint(mlr)
anova(mlr)
sigma(mlr)^2

c(SLR = summary(slr)$adj.r.squared, MLR = summary(mlr)$adj.r.squared)


## ---- part5-model-adequacy -------------------------------------------
e <- resid(mlr)
d <- e / sigma(mlr)
which(abs(d) > 2)

qqnorm(e, pch = 19); qqline(e, col = "red")

par(mfrow = c(2, 2))
plot(fitted(mlr), e, pch = 19, xlab = "Fitted value", ylab = "Residual")
abline(h = 0, lty = 2)
plot(df_clean$previous_year_grade_pct, e, pch = 19, xlab = "Previous Grade", ylab = "Residual")
abline(h = 0, lty = 2)
plot(df_clean$attendance_rate_pct, e, pch = 19, xlab = "Attendance Rate", ylab = "Residual")
abline(h = 0, lty = 2)
plot(df_clean$study_hours_per_week, e, pch = 19, xlab = "Study Hours", ylab = "Residual")
abline(h = 0, lty = 2)
par(mfrow = c(1, 1))

h <- hatvalues(mlr)
r <- rstandard(mlr)
D <- cooks.distance(mlr)

which(D > 1)

# Leverage และ Cook's distance สำหรับ Section 4.2 (h_max = 0.0098, D_max = 0.0095)
p <- length(coef(mlr)); n <- nrow(df_clean)
c(cutoff = 2 * p / n, n_high = sum(h > 2 * p / n), h_max = max(h), D_max = max(D))

which.max(D)
which.max(h)
plot(mlr, which = 4)

vif_manual <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  sapply(colnames(X), function(j)
    1 / (1 - summary(lm(X[, j] ~ X[, colnames(X) != j]))$r.squared))
}

vif_manual(mlr)


## ---- part6-variable-selection ---------------------------------------
cands <- c("previous_year_grade_pct", "attendance_rate_pct", 
           "study_hours_per_week", "parental_involvement_score", 
           "distance_to_school_km", "age")

full  <- lm(reformulate(cands, response = "final_grade_pct"), data = df_clean)
summary(full)                       # Model 3 ใน Table 2
null  <- lm(final_grade_pct ~ 1, data = df_clean)
scope <- reformulate(cands)

drop1(full, test = "F")

fwd  <- step(null, scope = scope, direction = "forward")
bwd  <- step(full, direction = "backward")
both <- step(null, scope = scope, direction = "both")

formula(fwd)
formula(bwd)
formula(both)


## ---- part7-final-model ----------------------------------------------
final_model <- lm(final_grade_pct ~ previous_year_grade_pct + attendance_rate_pct + 
                    study_hours_per_week, data = df_clean)

summary(final_model)
confint(final_model)
vif_manual(final_model)

par(mfrow = c(2, 2))
plot(final_model)
par(mfrow = c(1, 1))

max(cooks.distance(final_model))
range(resid(final_model))           # Section 4.3 (-76.0 ถึง 31.8)


## ---- part8-export-all-plots -----------------------------------------
dir.create("My_Regression_Project", showWarnings = FALSE)

# 1. บันทึกรูป Scatterplot Matrix แบบความละเอียดสูง
png("My_Regression_Project/eda_pairs_plot.png", width = 2000, height = 2000, res = 200)
pairs(df_clean[, num_vars], 
      pch = 20, 
      cex = 0.3,      
      cex.labels = 0.8
)
dev.off()


png("My_Regression_Project/final_model_plots.png", width = 1600, height = 1200, res = 150)
par(mfrow = c(2, 2))
plot(final_model)
par(mfrow = c(1, 1))
dev.off()


png("My_Regression_Project/Figure1_diagnostics.png", width = 2400, height = 800, res = 200)
par(mfrow = c(1, 3))
plot(final_grade_pct ~ previous_year_grade_pct, data = df_clean, pch = 19,
     col = rgb(0, 0, 0, 0.2), xlab = "Previous Year Grade (%)",
     ylab = "Final Grade (%)", main = "(a) Final vs Previous Grade")
abline(slr, col = "red", lwd = 2)
plot(mlr, which = 2, main = "(b) Model 2 Normal Plot", caption = "")
plot(mlr, which = 1, main = "(c) Model 2 Residuals vs Fitted", caption = "")
par(mfrow = c(1, 1))
dev.off()
