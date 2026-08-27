## Week 1: Data Cleaning and Preliminary Analysis with R
## Dataset: Titanic Passenger Data (Kaggle / Data Science Dojo public dataset)

df <- read.csv("/home/claude/rwork/data/titanic.csv", stringsAsFactors = FALSE)

cat("===== STRUCTURE (str) =====\n")
str(df)

cat("\n===== SUMMARY (summary) =====\n")
print(summary(df))

cat("\n===== DIMENSIONS =====\n")
print(dim(df))

cat("\n===== MISSING VALUES PER COLUMN =====\n")
missing_counts <- colSums(is.na(df) | df == "")
print(missing_counts)

cat("\n===== % MISSING (Age, Cabin, Embarked) =====\n")
pct_missing <- round(100 * missing_counts / nrow(df), 2)
print(pct_missing[pct_missing > 0])

## ---- Data Cleaning ----

# 1. Handle missing Age via median imputation (robust to skew/outliers)
median_age <- median(df$Age, na.rm = TRUE)
df$Age_imputed <- ifelse(is.na(df$Age), median_age, df$Age)
cat("\nMedian age used for imputation:", median_age, "\n")

# 2. Handle missing Embarked (2 blanks) -> impute with mode
embarked_mode <- names(sort(table(df$Embarked[df$Embarked != ""]), decreasing = TRUE))[1]
df$Embarked_clean <- ifelse(df$Embarked == "", embarked_mode, df$Embarked)
cat("Mode of Embarked used for imputation:", embarked_mode, "\n")

# 3. Cabin has ~77% missing -> create a binary flag instead of imputing
df$Has_Cabin <- ifelse(df$Cabin == "" | is.na(df$Cabin), 0, 1)

# 4. Outlier detection on Fare using IQR method
Q1 <- quantile(df$Fare, 0.25, na.rm = TRUE)
Q3 <- quantile(df$Fare, 0.75, na.rm = TRUE)
IQR_val <- IQR(df$Fare, na.rm = TRUE)
lower_bound <- Q1 - 1.5 * IQR_val
upper_bound <- Q3 + 1.5 * IQR_val
outliers_fare <- df$Fare[df$Fare < lower_bound | df$Fare > upper_bound]
cat("\nFare IQR bounds: [", lower_bound, ",", upper_bound, "]\n")
cat("Number of Fare outliers detected:", length(outliers_fare), "\n")

# 5. Cap extreme Fare outliers (winsorize) for a cleaned column
df$Fare_capped <- ifelse(df$Fare > upper_bound, upper_bound, df$Fare)

# 6. Normalization: min-max scale Age and Fare into new columns
minmax <- function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
df$Age_norm <- minmax(df$Age_imputed)
df$Fare_norm <- minmax(df$Fare_capped)

# 7. Encode categorical variables
df$Sex_encoded <- ifelse(df$Sex == "male", 1, 0)
df$Embarked_encoded <- as.integer(factor(df$Embarked_clean, levels = c("S", "C", "Q")))

cat("\n===== CLEANED DATA SNAPSHOT =====\n")
print(head(df[, c("PassengerId","Survived","Pclass","Sex","Sex_encoded",
                   "Age_imputed","Age_norm","Fare_capped","Fare_norm",
                   "Embarked_clean","Embarked_encoded","Has_Cabin")], 8))

## ---- Exploratory Analysis ----

cat("\n===== SURVIVAL RATE OVERALL =====\n")
print(round(prop.table(table(df$Survived)) * 100, 2))

cat("\n===== SURVIVAL RATE BY SEX =====\n")
print(round(prop.table(table(df$Sex, df$Survived), margin = 1) * 100, 2))

cat("\n===== SURVIVAL RATE BY CLASS =====\n")
print(round(prop.table(table(df$Pclass, df$Survived), margin = 1) * 100, 2))

cat("\n===== CORRELATION MATRIX (numeric vars) =====\n")
num_vars <- df[, c("Survived","Pclass","Age_imputed","SibSp","Parch","Fare_capped","Sex_encoded","Has_Cabin")]
corr_mat <- cor(num_vars, use = "complete.obs")
print(round(corr_mat, 2))

write.csv(df, "/home/claude/rwork/data/titanic_cleaned.csv", row.names = FALSE)

## ---- Visual aids ----
png("/home/claude/rwork/plots/w1_age_hist.png", width = 900, height = 600, res = 120)
hist(df$Age_imputed, breaks = 30, col = "steelblue", main = "Distribution of Passenger Age (Imputed)",
     xlab = "Age (years)")
dev.off()

png("/home/claude/rwork/plots/w1_fare_boxplot.png", width = 900, height = 600, res = 120)
boxplot(Fare ~ Pclass, data = df, col = c("tomato","gold","seagreen"),
        main = "Fare Distribution by Passenger Class (before capping)",
        xlab = "Passenger Class", ylab = "Fare")
dev.off()

png("/home/claude/rwork/plots/w1_survival_bar.png", width = 900, height = 600, res = 120)
counts <- table(df$Sex, df$Survived)
barplot(counts, beside = TRUE, col = c("lightpink","lightblue"),
        legend.text = rownames(counts), args.legend = list(x = "topright"),
        main = "Survival Count by Sex", xlab = "Survived (0 = No, 1 = Yes)", ylab = "Count")
dev.off()

png("/home/claude/rwork/plots/w1_corrplot.png", width = 900, height = 800, res = 120)
library(corrplot)
corrplot(corr_mat, method = "color", type = "upper", addCoef.col = "black",
         tl.col = "black", tl.srt = 45, number.cex = 0.7,
         title = "Correlation Matrix of Numeric Variables", mar = c(0,0,2,0))
dev.off()

cat("\nDone. Plots written to /home/claude/rwork/plots/\n")
