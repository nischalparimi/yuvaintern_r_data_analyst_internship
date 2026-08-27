## Week 2: Data Visualization and Insight Communication using R
## Continuing with the cleaned Titanic dataset from Week 1

library(ggplot2)

df <- read.csv("/home/claude/rwork/data/titanic_cleaned.csv", stringsAsFactors = FALSE)
df$Survived_lbl <- factor(df$Survived, levels = c(0,1), labels = c("Did Not Survive","Survived"))
df$Pclass_lbl   <- factor(df$Pclass, levels = c(1,2,3), labels = c("1st Class","2nd Class","3rd Class"))

theme_set(theme_minimal(base_size = 13))

## 1. Bar chart: Survival counts by passenger class
p1 <- ggplot(df, aes(x = Pclass_lbl, fill = Survived_lbl)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("Did Not Survive" = "#d95f5f", "Survived" = "#5f9ea0")) +
  labs(title = "Survival Counts by Passenger Class", x = "Passenger Class", y = "Number of Passengers", fill = "Outcome")
ggsave("/home/claude/rwork/plots/w2_bar_class_survival.png", p1, width = 7, height = 5, dpi = 130)

## 2. Histogram: Age distribution split by survival
p2 <- ggplot(df, aes(x = Age_imputed, fill = Survived_lbl)) +
  geom_histogram(binwidth = 5, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = c("Did Not Survive" = "#d95f5f", "Survived" = "#5f9ea0")) +
  labs(title = "Age Distribution by Survival Outcome", x = "Age (years)", y = "Count", fill = "Outcome")
ggsave("/home/claude/rwork/plots/w2_hist_age_survival.png", p2, width = 7, height = 5, dpi = 130)

## 3. Scatter plot: Fare vs Age, colored by class, sized by family size
df$FamilySize <- df$SibSp + df$Parch + 1
p3 <- ggplot(df, aes(x = Age_imputed, y = Fare_capped, color = Pclass_lbl, size = FamilySize)) +
  geom_point(alpha = 0.6) +
  labs(title = "Fare vs Age by Passenger Class", x = "Age (years)", y = "Fare (capped)",
       color = "Class", size = "Family Size")
ggsave("/home/claude/rwork/plots/w2_scatter_fare_age.png", p3, width = 7.5, height = 5, dpi = 130)

## 4. Line chart: Survival rate trend across binned age groups
df$AgeGroup <- cut(df$Age_imputed, breaks = c(0,10,20,30,40,50,60,80),
                    labels = c("0-10","11-20","21-30","31-40","41-50","51-60","61+"))
agg <- aggregate(Survived ~ AgeGroup, data = df, FUN = mean)
agg$SurvivalRate <- agg$Survived * 100
p4 <- ggplot(agg, aes(x = AgeGroup, y = SurvivalRate, group = 1)) +
  geom_line(color = "#3a6ea5", linewidth = 1.2) +
  geom_point(color = "#3a6ea5", size = 3) +
  labs(title = "Survival Rate Trend Across Age Groups", x = "Age Group", y = "Survival Rate (%)")
ggsave("/home/claude/rwork/plots/w2_line_survival_age.png", p4, width = 7, height = 5, dpi = 130)

## 5. Boxplot: Fare distribution by embarkation port
p5 <- ggplot(df, aes(x = Embarked_clean, y = Fare_capped, fill = Embarked_clean)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Fare Distribution by Port of Embarkation", x = "Port (S=Southampton, C=Cherbourg, Q=Queenstown)", y = "Fare (capped)")
ggsave("/home/claude/rwork/plots/w2_box_fare_embarked.png", p5, width = 7, height = 5, dpi = 130)

## 6. Stacked bar: Sex + Survival proportion
p6 <- ggplot(df, aes(x = Sex, fill = Survived_lbl)) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = c("Did Not Survive" = "#d95f5f", "Survived" = "#5f9ea0")) +
  labs(title = "Proportion of Survival by Sex", x = "Sex", y = "Proportion", fill = "Outcome")
ggsave("/home/claude/rwork/plots/w2_stacked_sex_survival.png", p6, width = 6.5, height = 5, dpi = 130)

cat("Age-group survival rate table:\n")
print(agg)

cat("\nAll Week 2 visualizations saved to /home/claude/rwork/plots/\n")
