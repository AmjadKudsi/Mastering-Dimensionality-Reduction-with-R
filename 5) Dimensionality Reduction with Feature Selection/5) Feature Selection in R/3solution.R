library(caret)

# Load dataset
data(mtcars)

y <- mtcars$mpg
X <- subset(mtcars, select = -mpg)

set.seed(42)
idx <- createDataPartition(y, p = 0.7, list = FALSE)
X_train <- X[idx, ]; y_train <- y[idx]

# TODO: Train a linear model on standardized predictors (like in Task 1)
X_train_scaled <- as.data.frame(scale(X_train))
fit <- lm(y_train ~ ., data = X_train_scaled)
summary(fit)

# TODO: Select important features using a 0.5 threshold on |standardized coefficients|
# Drop intercept, get |coef|
coefs <- coef(fit)[-1]
abs_coefs <- abs(coefs)

# Rank by importance
sorted_imp <- sort(abs_coefs, decreasing = TRUE)
print(sorted_imp)

# Pick top k, e.g., top 4
top_n <- 4
important_features <- names(sorted_imp)[1:top_n]
print(important_features)

# print(selected)
threshold <- 0.5
selected_features <- names(abs_coefs[abs_coefs > threshold])
print(selected_features)