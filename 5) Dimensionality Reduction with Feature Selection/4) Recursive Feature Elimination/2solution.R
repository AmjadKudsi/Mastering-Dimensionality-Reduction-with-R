# Install/load packages
library(mlbench)
library(caret)
library(rpart)

# Generate synthetic data
set.seed(1)
data <- mlbench.friedman1(n = 1000, sd = 1)
X <- as.data.frame(data$x)
y <- factor(ifelse(data$y > median(data$y), "Class1", "Class2"))

# Add some redundant (noise) features
set.seed(1)
X$Noise1 <- rnorm(1000)
X$Noise2 <- rnorm(1000)
X$Noise3 <- rnorm(1000)
X$Noise4 <- rnorm(1000)
X$Noise5 <- rnorm(1000)

# rpart-compatible RFE hooks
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

# Run RFE to select the top 5 features  <-- Change this to 3
set.seed(1)
rfe_result <- rfe(X, y, sizes = 3, rfeControl = ctrl)

# Outputs
print("Selected Features:")
print(rfe_result$optVariables)
print("Feature Rankings (first few rows):")
print(head(rfe_result$variables))