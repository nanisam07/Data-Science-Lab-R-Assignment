# Q4: Logistic Regression and Model Evaluation
# Dataset: UCLA binary graduate admission data (admit, GRE, GPA, rank)

required <- c("ResourceSelection", "pROC", "caret")
for (p in required) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(ResourceSelection)
library(pROC)
library(caret)

dir.create("outputs", showWarnings = FALSE)
DATA_URL <- "https://stats.idre.ucla.edu/stat/data/binary.csv"
admission <- read.csv(DATA_URL)
admission$rank <- as.factor(admission$rank)

cat("--- Admission dataset structure ---\n")
str(admission)
print(summary(admission))

set.seed(123)
index <- createDataPartition(admission$admit, p = 0.8, list = FALSE)
train <- admission[index, ]
test <- admission[-index, ]

model <- glm(admit ~ gre + gpa + rank, data = train, family = binomial)
cat("\n--- Logistic regression summary ---\n")
print(summary(model))

coefficients_table <- summary(model)$coefficients
odds_ratios <- exp(coef(model))
cat("\n--- Odds ratios ---\n")
print(odds_ratios)

probabilities <- predict(model, newdata = test, type = "response")
predicted_class <- ifelse(probabilities >= 0.5, 1, 0)
predicted_class <- factor(predicted_class, levels = c(0, 1))
actual_class <- factor(test$admit, levels = c(0, 1))

confusion <- confusionMatrix(predicted_class, actual_class, positive = "1")
cat("\n--- Confusion matrix and classification metrics ---\n")
print(confusion)

roc_object <- pROC::roc(test$admit, probabilities, quiet = TRUE)
auc_value <- as.numeric(pROC::auc(roc_object))
cat("\nAUC:", auc_value, "\n")

# Likelihood Ratio Test: compare full model with intercept-only model.
null_model <- glm(admit ~ 1, data = train, family = binomial)
lrt <- anova(null_model, model, test = "Chisq")
cat("\n--- Likelihood Ratio Test ---\n")
print(lrt)

# Hosmer-Lemeshow goodness-of-fit test.
hl <- ResourceSelection::hoslem.test(train$admit, fitted(model), g = 10)
cat("\n--- Hosmer-Lemeshow Test ---\n")
print(hl)

png("outputs/q4_roc_curve.png", width = 900, height = 700)
plot(roc_object, main = paste("ROC Curve (AUC =", round(auc_value, 3), ")"))
dev.off()

write.csv(coefficients_table, "outputs/q4_coefficients.csv")
write.csv(data.frame(Variable = names(odds_ratios), Odds_Ratio = odds_ratios),
          "outputs/q4_odds_ratios.csv", row.names = FALSE)
write.csv(as.data.frame(confusion$table), "outputs/q4_confusion_matrix.csv", row.names = FALSE)
cat("\nQ4 completed. Model results and ROC plot saved in outputs/.\\n")
