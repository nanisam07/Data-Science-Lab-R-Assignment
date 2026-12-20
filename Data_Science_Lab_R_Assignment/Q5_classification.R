# Q5: Classification Using k-NN, Naive Bayes and Decision Tree
# Dataset: Iris (downloaded from public web storage)

required <- c("class", "e1071", "rpart", "caret")
for (p in required) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(class)
library(e1071)
library(rpart)
library(caret)

dir.create("outputs", showWarnings = FALSE)
DATA_URL <- "https://raw.githubusercontent.com/mwaskom/seaborn-data/master/iris.csv"
iris_data <- read.csv(DATA_URL)
iris_data$species <- as.factor(iris_data$species)

set.seed(123)
index <- createDataPartition(iris_data$species, p = 0.8, list = FALSE)
train <- iris_data[index, ]
test <- iris_data[-index, ]

x_train <- scale(train[, 1:4])
x_test <- scale(test[, 1:4],
                center = attr(x_train, "scaled:center"),
                scale = attr(x_train, "scaled:scale"))
y_train <- train$species
y_test <- test$species

# 1. k-Nearest Neighbors
knn_prediction <- class::knn(train = x_train, test = x_test,
                             cl = y_train, k = 5)

# 2. Naive Bayes
naive_bayes_model <- e1071::naiveBayes(species ~ ., data = train)
nb_prediction <- predict(naive_bayes_model, newdata = test)

# 3. Decision Tree
tree_model <- rpart::rpart(species ~ ., data = train, method = "class")
tree_prediction <- predict(tree_model, newdata = test, type = "class")

calculate_metrics <- function(actual, predicted, model_name) {
  cm <- caret::confusionMatrix(
    factor(predicted, levels = levels(actual)),
    factor(actual, levels = levels(actual))
  )
  by_class <- cm$byClass
  data.frame(
    Model = model_name,
    Accuracy = unname(cm$overall["Accuracy"]),
    Precision_Macro = mean(by_class[, "Precision"], na.rm = TRUE),
    Recall_Macro = mean(by_class[, "Recall"], na.rm = TRUE),
    F1_Macro = mean(by_class[, "F1"], na.rm = TRUE)
  )
}

results <- rbind(
  calculate_metrics(y_test, knn_prediction, "k-NN (k=5)"),
  calculate_metrics(y_test, nb_prediction, "Naive Bayes"),
  calculate_metrics(y_test, tree_prediction, "Decision Tree")
)

cat("--- Classification model comparison ---\n")
print(results)
cat("\n--- Confusion matrix: k-NN ---\n")
print(confusionMatrix(knn_prediction, y_test))
cat("\n--- Confusion matrix: Naive Bayes ---\n")
print(confusionMatrix(nb_prediction, y_test))
cat("\n--- Confusion matrix: Decision Tree ---\n")
print(confusionMatrix(tree_prediction, y_test))

png("outputs/q5_decision_tree.png", width = 1000, height = 700)
plot(tree_model, uniform = TRUE, margin = 0.1)
text(tree_model, use.n = TRUE, all = TRUE, cex = 0.8)
dev.off()

write.csv(results, "outputs/q5_model_comparison.csv", row.names = FALSE)
cat("\nBest model by test accuracy:",
    results$Model[which.max(results$Accuracy)], "\n")
cat("Q5 completed. Metrics and decision tree plot saved in outputs/.\\n")
