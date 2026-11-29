data(iris)

# TODO: Implement chi2_score(x, y, nbins=5) that discretizes x and returns chisq.test statistic
chi2_score <- function(x, y, nbins = 5) {
  # Quantile-based bins create reasonably balanced categories
  qs <- unique(quantile(x, probs = seq(0, 1, length.out = nbins + 1), na.rm = TRUE))
  if (length(qs) < 3) return(0)  # not enough cut points if feature is near-constant
  bins <- cut(x, breaks = qs, include.lowest = TRUE, right = TRUE)
  tbl  <- table(bins, y)
  suppressWarnings(as.numeric(chisq.test(tbl)$statistic))
}

# Apply to iris
X <- iris[, 1:4]
y <- iris$Species

# TODO: Compute a weights vector (chi-square scores) for the four numeric features
scores <- vapply(X, chi2_score, numeric(1), y = y, nbins = 5)

# TODO: Select the top 2 features by score
k <- 2
selected_idx <- order(scores, decreasing = TRUE)[seq_len(k)]
selected_features <- names(scores)[selected_idx]


# TODO: Print the selected feature names and the full scores vector
print(scores)
print(selected_features)