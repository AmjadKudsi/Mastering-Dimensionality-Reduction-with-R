# Load necessary libraries
library(caret)
library(rpart)

# Load the Iris dataset
data(iris)
X <- iris[, -5]
y <- iris[, 5]

# TODO: Create an rpart-compatible function set for RFE (fit via caret::train, rank via varImp)
rpartFuncs <- caret::caretFuncs
rpartFuncs$fit <- function(x, y, first, last, ...){
    caret::train(x = x, y = y,
                    method = "rpart",
                    trControl = trainControl(method = "cv"),
                    ...)
}
rpartFuncs$rank <- function(object, x, y){
    vi <- varImp(object, scale = FALSE)$importance
    out <- data.frame(var = rownames(vi), Overall = vi$Overall, row.names = NULL)
    out[order(out$Overall, decreasing = TRUE), , drop = FALSE]
}
ctrl <- rfeControl(functions = rpartFuncs, method = "cv", number = 10)

# TODO: Run RFE to select the top 2 features
set.seed(42)
rfe_result <- rfe(X, factor(y),
                    sizes = 2,
                    rfeControl = ctrl)

# Retrieving the feature ranking
ranking <- rfe_result$variables
print("Feature Rankings (first few rows):")
print(head(ranking))

# Retrieving the selected feature names based on the ranking
selected_features <- rfe_result$optVariables
print("Selected Features:")
print(selected_features)