library(caret)

# Load dataset
data(mtcars)

# Target and predictors
y <- mtcars$mpg
X <- subset(mtcars, select = -mpg)

# Train/test split for realism (model fit uses training set)
set.seed(42)
idx <- createDataPartition(y, p = 0.7, list = FALSE)
X_train <- X[idx, ]; y_train <- y[idx]

# Standardize predictors
X_train_scaled <- as.data.frame(scale(X_train))

# Fit linear regression on standardized predictors
fit <- lm(y_train ~ ., data = X_train_scaled)

# Rank by absolute standardized coefficients
coefs <- coef(fit)[-1]               # drop intercept
abs_coefs <- abs(coefs)
top4 <- names(sort(abs_coefs, decreasing = TRUE))[1:4]

print(top4)