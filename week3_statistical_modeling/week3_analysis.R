## Week 3: Statistical Analysis and Predictive Modeling using R
## Dataset: Titanic (cleaned) - predicting Survived (binary classification)

set.seed(42)
df <- read.csv("/home/claude/rwork/data/titanic_cleaned.csv", stringsAsFactors = FALSE)
df$FamilySize <- df$SibSp + df$Parch + 1

## ---- Hypothesis Testing ----

cat("===== HYPOTHESIS 1: Does Sex affect survival? (Chi-square test) =====\n")
tab_sex <- table(df$Sex, df$Survived)
print(tab_sex)
chi_sex <- chisq.test(tab_sex)
print(chi_sex)

cat("\n===== HYPOTHESIS 2: Does Passenger Class affect survival? (Chi-square test) =====\n")
tab_class <- table(df$Pclass, df$Survived)
chi_class <- chisq.test(tab_class)
print(chi_class)

cat("\n===== HYPOTHESIS 3: Do survivors and non-survivors differ in Age? (t-test) =====\n")
t_age <- t.test(Age_imputed ~ Survived, data = df)
print(t_age)

cat("\n===== NORMALITY CHECK: Shapiro-Wilk on Fare (sampled, n=500 max) =====\n")
set.seed(1)
sample_fare <- sample(df$Fare_capped, min(500, nrow(df)))
print(shapiro.test(sample_fare))
cat("(p < 0.05 indicates Fare is not normally distributed - consistent with its right-skewed nature)\n")

## ---- Train/Test Split ----
n <- nrow(df)
train_idx <- sample(seq_len(n), size = floor(0.8 * n))
train <- df[train_idx, ]
test  <- df[-train_idx, ]
cat("\nTrain size:", nrow(train), " Test size:", nrow(test), "\n")

## ---- Model 1: Logistic Regression ----
log_model <- glm(Survived ~ Pclass + Sex_encoded + Age_imputed + SibSp + Parch + Fare_capped + Has_Cabin,
                  data = train, family = binomial)
cat("\n===== LOGISTIC REGRESSION SUMMARY =====\n")
print(summary(log_model))

pred_prob <- predict(log_model, newdata = test, type = "response")
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

conf_mat <- table(Predicted = pred_class, Actual = test$Survived)
cat("\n===== CONFUSION MATRIX (Logistic Regression) =====\n")
print(conf_mat)

accuracy <- sum(diag(conf_mat)) / sum(conf_mat)
precision <- conf_mat["1","1"] / sum(conf_mat["1",])
recall <- conf_mat["1","1"] / sum(conf_mat[,"1"])
f1 <- 2 * precision * recall / (precision + recall)
cat("\nAccuracy:", round(accuracy,3), " Precision:", round(precision,3),
    " Recall:", round(recall,3), " F1:", round(f1,3), "\n")

## ---- 5-fold Cross Validation ----
library(caret)
train$Survived_f <- factor(ifelse(train$Survived == 1, "Yes", "No"))
ctrl <- trainControl(method = "cv", number = 5, classProbs = TRUE, summaryFunction = twoClassSummary)
cv_model <- train(Survived_f ~ Pclass + Sex_encoded + Age_imputed + SibSp + Parch + Fare_capped + Has_Cabin,
                   data = train, method = "glm", family = "binomial",
                   trControl = ctrl, metric = "ROC")
cat("\n===== 5-FOLD CROSS-VALIDATION RESULTS =====\n")
print(cv_model)

## ---- Diagnostic plots ----
png("/home/claude/rwork/plots/w3_residuals.png", width = 900, height = 700, res = 120)
par(mfrow = c(2,2))
plot(log_model)
dev.off()

## ROC curve (manual, base R, avoids extra deps)
thresholds <- seq(0, 1, by = 0.01)
tpr <- sapply(thresholds, function(t) {
  pc <- ifelse(pred_prob > t, 1, 0)
  tp <- sum(pc == 1 & test$Survived == 1); fn <- sum(pc == 0 & test$Survived == 1)
  if ((tp+fn) == 0) return(0) else return(tp/(tp+fn))
})
fpr <- sapply(thresholds, function(t) {
  pc <- ifelse(pred_prob > t, 1, 0)
  fp <- sum(pc == 1 & test$Survived == 0); tn <- sum(pc == 0 & test$Survived == 0)
  if ((fp+tn) == 0) return(0) else return(fp/(fp+tn))
})
auc <- sum(diff(sort(fpr)) * (tpr[order(fpr)][-1] + tpr[order(fpr)][-length(tpr)]) / 2) * -1
png("/home/claude/rwork/plots/w3_roc_curve.png", width = 800, height = 700, res = 120)
plot(fpr, tpr, type = "l", col = "#3a6ea5", lwd = 2,
     main = paste("ROC Curve (approx. AUC =", round(abs(auc),3), ")"),
     xlab = "False Positive Rate", ylab = "True Positive Rate")
abline(0, 1, lty = 2, col = "gray")
dev.off()

png("/home/claude/rwork/plots/w3_confmat_heatmap.png", width = 700, height = 600, res = 120)
cm_df <- as.data.frame(conf_mat)
library(ggplot2)
gp <- ggplot(cm_df, aes(x = Actual, y = Predicted, fill = Freq)) +
  geom_tile() + geom_text(aes(label = Freq), size = 6) +
  scale_fill_gradient(low = "white", high = "#3a6ea5") +
  labs(title = "Confusion Matrix Heatmap - Logistic Regression") +
  theme_minimal(base_size = 13)
print(gp)
dev.off()

cat("\nAll Week 3 diagnostic plots saved to /home/claude/rwork/plots/\n")
