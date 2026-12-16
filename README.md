# Socioeconomic Factors Affecting Student Academic Grades

A statistical modeling project using **Simple and Multiple Linear Regression in R** to investigate how previous academic performance, study habits, and socioeconomic factors influence students' final grades ($n = 11,143$ complete records from Kaggle).

## My Contribution (Group Project)
* **Role:** Statistical Programmer / R Developer
* **Responsibilities:** 
  * Designed and implemented the **entire R analysis script** (`regression_analysis_code.R`), covering data cleaning (`readr`), exploratory data analysis (EDA), outlier screening, model fitting (SLR & MLR), diagnostic testing, variable selection, and high-resolution plot generation.
  * Authored **Section 4.3 (Variable Selection and Final Model)** of the final report, interpreting partial F-tests, stepwise selection results, confidence intervals, and diagnostic metrics ($VIF$ and Cook's distance).

## Project Files
* **R Analysis Script:** [regression_analysis_code.R](./regression_analysis_code.R) — Complete R code from data import and EDA to model diagnostics, variable selection, and visualization exports.
* **Final Report (PDF):** [View Report (PDF)](./Socioeconomic%20Factors%20Affecting%20Student%20Academic%20Grades%20Report.pdf) — Full academic paper detailing methodology, statistical tables, diagnostic plots, and conclusions.
* **Dataset:** [student_grade_ses_dataset.csv](./student_grade_ses_dataset.csv) — Raw dataset sourced from Kaggle (*Grade Prediction Based on Socioeconomic Factors*).

## Key Statistical Findings
* **Final Optimal Model (Model 4):** Selected consistently via partial F-tests, forward, backward, and stepwise selection ($\text{Adjusted } R^2 = 0.2819$, $\hat{\sigma} = 9.91\%$):
  $$\widehat{\text{Final Grade}} = 20.767 + 0.521(\text{Previous Grade}) + 0.117(\text{Attendance Rate}) + 0.251(\text{Study Hours/Week})$$
* **Insignificant Predictors Dropped:** Parental involvement score, distance to school (km), and student age showed no statistically significant effect ($p > 0.4$) and were excluded.
* **Model Diagnostics:** Confirmed minimal multicollinearity ($VIF \le 1.08$) and no overly influential outliers ($D_{\max} = 0.0100 < 1$), though residual plots revealed a heavy left tail driven by a small subset of underperforming students.

## How to Run
Ensure you have **R (4.3.3+)** and the `readr` package installed, place `student_grade_ses_dataset.csv` in your working directory, and run:
```r
source("regression_analysis_code.R")
