# Q3: Simple and Multiple Linear Regression
# Housing dataset: Boston Housing data hosted as CSV.
# Target is MEDV (median home value); predictors include RM, AGE, TAX, PTRATIO, etc.
# This dataset uses available housing attributes because the source does not contain
# a literal floor-area / bedroom-count schema.

required <- c("ggplot2", "caret", "MASS")
for (p in required) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(ggplot2)
library(caret)
library(MASS)

dir.create("outputs", showWarnings = FALSE)
DATA_URL <- "https://raw.githubusercontent.com/selva86/datasets/master/BostonHousing.csv"
housing <- read.csv(DATA_URL)

cat("--- Housing data structure ---\n")
str(housing)
cat("\n--- Summary ---\n")
print(summary(housing))

# Identify target and numeric predictors.
target <- if ("medv" %in% tolower(names(housing))) names(housing)[tolower(names(housing)) == "medv"][1] else names(housing)[ncol(housing)]
numeric_names <- names(housing)[vapply(housing, is.numeric, logical(1))]
predictors <- setdiff(numeric_names, target)
if (length(predictors) < 2) stop("Housing CSV must contain a numeric target and at least two numeric predictors.")

housing <- housing[complete.cases(housing[, c(target, predictors)]), ]
set.seed(123)
train_index <- createDataPartition(housing[[target]], p = 0.8, list = FALSE)
train <- housing[train_index, ]
test <- housing[-train_index, ]

# Simple regression uses the numeric predictor most correlated with the target.
correlations <- sapply(train[, predictors, drop = FALSE],
                       function(x) cor(x, train[[target]], use = "complete.obs"))
simple_predictor <- names(which.max(abs(correlations)))
simple_formula <- as.formula(paste(target, "~", simple_predictor))
multiple_formula <- as.formula(paste(target, "~", paste(predictors, collapse = " + ")))

simple_model <- lm(simple_formula, data = train)
multiple_model <- lm(multiple_formula, data = train)

simple_pred <- predict(simple_model, newdata = test)
multiple_pred <- predict(multiple_model, newdata = test)

regression_metrics <- function(actual, predicted, model) {
  data.frame(
    R_Squared = summary(model)$r.squared,
    Adjusted_R_Squared = summary(model)$adj.r.squared,
    MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2))
  )
}

simple_metrics <- regression_metrics(test[[target]], simple_pred, simple_model)
multiple_metrics <- regression_metrics(test[[target]], multiple_pred, multiple_model)
comparison <- rbind(
  cbind(Model = "Simple Linear Regression", simple_metrics),
  cbind(Model = "Multiple Linear Regression", multiple_metrics)
)

cat("\nSimple model predictor:", simple_predictor, "\n")
cat("\n--- Simple regression summary ---\n")
print(summary(simple_model))
cat("\n--- Multiple regression summary ---\n")
print(summary(multiple_model))
cat("\n--- Test-set model comparison ---\n")
print(comparison)

# Residual analysis for multiple regression.
png("outputs/q3_residual_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(multiple_model)
dev.off()

prediction_plot <- data.frame(Actual = test[[target]], Predicted = multiple_pred)
p <- ggplot(prediction_plot, aes(x = Actual, y = Predicted)) +
  geom_point(color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(title = "Multiple Regression: Actual vs Predicted",
       x = "Actual house value", y = "Predicted house value") +
  theme_minimal()
print(p)
ggsave("outputs/q3_actual_vs_predicted.png", p, width = 7, height = 5)

write.csv(comparison, "outputs/q3_model_comparison.csv", row.names = FALSE)
write.csv(prediction_plot, "outputs/q3_predictions.csv", row.names = FALSE)
cat("\nQ3 completed. Metrics, predictions and residual diagnostics saved in outputs/.\\n")
