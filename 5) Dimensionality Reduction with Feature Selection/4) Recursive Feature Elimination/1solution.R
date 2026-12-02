# Load necessary libraries
library(mlbench)
library(caret)
library(rpart)

# Creating a synthetic dataset to simulate predicting creditworthiness
set.seed(42)
data <- mlbench.friedman1(n = 100, sd = 1)
X <- as.data.frame(data$x)
y <- factor(ifelse(data$y > median(data$y), "Class1", "Class2"))

# Define an rpart-compatible function set for RFE
rpartFuncs <- caret::caretFuncs
rpartFuncs$fit <- function(x, y, first, last, ...) {
  caret::train(x = x, y = y,
               method = "rpart",
               trControl = trainControl(method = "cv"),
               ...)
}
rpartFuncs$rank <- function(object, x, y) {
  vi <- varImp(object, scale = FALSE)$importance
  out <- data.frame(var = rownames(vi), Overall = vi$Overall, row.names = NULL)
  out[order(out$Overall, decreasing = TRUE), , drop = FALSE]
}

ctrl <- rfeControl(functions = rpartFuncs, method = "cv", number = 10)

# Run RFE to select the top 3 features
set.seed(42)
rfe_result <- rfe(X, y, sizes = 3, rfeControl = ctrl)

# Getting the ranking of the features
selected_features <- rfe_result$optVariables
feature_rankings <- rfe_result$variables

# Printing the ranking of features
print("Selected Features:")
print(selected_features)
print("Feature Rankings (first few rows):")
print(head(feature_rankings))