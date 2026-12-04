# Load necessary libraries
library(mlbench)
library(caret)
library(rpart)

# Generate synthetic data
set.seed(7)
data <- mlbench.friedman1(n = 200, sd = 1)
X <- as.data.frame(data$x)
y <- factor(ifelse(data$y > median(data$y), "Class1", "Class2")) # Convert to classification

# Add some redundant (noise) features
set.seed(7)
X$Noise1 <- rnorm(200)
X$Noise2 <- rnorm(200)

# TODO: Create an rpart-compatible function set and RFE control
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


# TODO: Run RFE to select the top 3 features
set.seed(57)
rfe_result <- rfe(X, factor(y),
                  sizes = 3,
                  rfeControl = ctrl)

# TODO: Print out the selected features and their rankings

# Selected features
selected_features <- rfe_result$optVariables
print("Selected Features:")
print(selected_features)

# Feature rankings (across resamples)
feature_rankings <- rfe_result$variables
print("Feature Rankings (first few rows):")
print(head(feature_rankings))