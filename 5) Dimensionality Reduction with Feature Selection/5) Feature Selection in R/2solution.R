library(caret)

# Load dataset
data(mtcars)

y <- mtcars$mpg
X <- subset(mtcars, select = -mpg)

set.seed(42)
idx <- createDataPartition(y, p = 0.7, list = FALSE)
X_train <- X[idx, ]; y_train <- y[idx]

# Standardize predictors and fit linear model
X_train_scaled <- as.data.frame(scale(X_train))
fit <- lm(y_train ~ ., data = X_train_scaled)

# TODO: Set threshold to 0.5 on |standardized coefficients| and print selected features
coefs <- coef(fit)[-1]
abs_coefs <- abs(coefs)

threshold <- 0.5
selected <- names(abs_coefs[abs_coefs > threshold])

print(selected)