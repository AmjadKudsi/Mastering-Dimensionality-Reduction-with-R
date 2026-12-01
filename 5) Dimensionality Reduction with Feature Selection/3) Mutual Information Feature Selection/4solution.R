# Load necessary libraries
library(ggplot2)

# TODO: Load the mtcars dataset and define target/features
data(mtcars)

# TODO: Implement or reuse the mutual_info() function from the lesson
mutual_info <- function(x, y, nbins = 5) {
  # Discretize numeric x into quantile bins
  qs <- unique(quantile(x, probs = seq(0, 1, length.out = nbins + 1), na.rm = TRUE))
  if (length(qs) < 3) return(0)  # near-constant feature guard
  x_binned <- cut(x, breaks = qs, include.lowest = TRUE, right = TRUE)

  # Contingency table and probabilities
  tbl   <- table(x_binned, y)
  joint <- prop.table(tbl)
  px    <- rowSums(joint)
  py    <- colSums(joint)

# TODO: Compute the Mutual Information between features and the target
 mi <- 0
  for (i in seq_along(px)) {
    for (j in seq_along(py)) {
      if (joint[i, j] > 0) {
        mi <- mi + joint[i, j] * log(joint[i, j] / (px[i] * py[j]))
      }
    }
  }
  mi  # nats
}

# TODO: Convert the MI scores into a data frame and visualize them
data(mtcars)
y <- factor(mtcars$am, labels = c("Automatic", "Manual"))
X <- subset(mtcars, select = -am)

# Compute MI scores
scores <- sapply(X, mutual_info, y = y, nbins = 5)
print(scores)

mi_df <- data.frame(Feature = names(scores), MI = as.numeric(scores))
mi_df_sorted <- mi_df[order(-mi_df$MI), ]

ggplot(mi_df_sorted, aes(x = reorder(Feature, MI), y = MI)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Feature Importance using Mutual Information (mtcars)",
       x = "Feature", y = "Mutual Information") +
  theme_bw()