# Titanic R Data Analyst Internship

Virtual R Data Analyst Internship — YuvaIntern (NSDC)
4-week project analyzing the Titanic passenger dataset using R: data cleaning, visualization, statistical analysis, and predictive modeling.

## Dataset

`data/titanic.csv` — public Titanic passenger dataset (891 rows, 12 columns), sourced from the
[Data Science Dojo Titanic dataset](https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv).
Chosen for its mix of missing values (Age, Cabin, Embarked) and categorical/numerical variables.

## Structure

| Folder | Contents |
|---|---|
| `week1_data_cleaning/` | `week1_analysis.R` — missing value imputation, outlier capping, normalization, encoding, EDA. `Week1_Data_Cleaning_Report.docx` — write-up. |
| `week2_visualization/` | `week2_analysis.R` — 6 ggplot2 visualizations (bar, histogram, scatter, line, boxplot, stacked bar). `Week2_Visualization_Report.docx` — write-up. |
| `week3_statistical_modeling/` | `week3_analysis.R` — chi-square tests, t-test, Shapiro-Wilk test, logistic regression with 5-fold CV. `Week3_Statistical_Modeling_Report.docx` — write-up. |
| `week4_final_report/` | `Week4_Comprehensive_Final_Report.docx` — consolidated final report integrating all three weeks. |

## Tools

R (base, ggplot2, caret, corrplot), run via Rscript.

## Key Results

- Logistic regression predicting survival: **78.2% test accuracy**, **ROC-AUC ≈ 0.85** (5-fold cross-validated)
- Strongest predictors: Sex, Passenger Class, Age, SibSp, Has_Cabin, Fare
- Sex and Passenger Class are statistically significant predictors of survival (chi-square, p < 0.001)

## How to Run

```bash
Rscript week1_data_cleaning/week1_analysis.R
Rscript week2_visualization/week2_analysis.R
Rscript week3_statistical_modeling/week3_analysis.R
```

Each script reads from `data/` and writes cleaned data / plots used in the corresponding weekly report.
