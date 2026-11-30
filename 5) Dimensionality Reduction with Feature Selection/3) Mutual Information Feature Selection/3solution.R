# Load necessary libraries
library(ggplot2)

# Load dataset
data(mtcars)

# TODO: Compute that mutual relationship metric between each feature and the target variable.
mutual_info <- function(x, y, nbins = 5) {

  qs <- unique(quantile(x, probs = seq(0, 1, length.out = nbins + 1), na.rm = TRUE))
  if (length(qs) < 3) return(0)  # near-constant feature guard
  x_binned <- cut(x, breaks = qs, include.lowest = TRUE, right = TRUE)

  # Contingency table and probabilities
  tbl   <- table(x_binned, y)
  joint <- prop.table(tbl)
  px    <- rowSums(joint)
  py    <- colSums(joint)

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

# Convert the result to a data frame for easier handling
y <- factor(mtcars$am, labels = c("Automatic", "Manual"))
X <- subset(mtcars, select = -am)
scores <- sapply(X, mutual_info, y = y, nbins = 5)
mi_df <- data.frame(Feature = names(scores), MI = as.numeric(scores))

# Select features with mutual information greater than 0.5
selected_features <- mi_df[mi_df$MI > 0.5, "Feature"]

# Visualize the importance using a bar chart
mi_df_sorted <- mi_df[order(-mi_df$MI), ]
plot <- ggplot(mi_df_sorted, aes(x = reorder(Feature, MI), y = MI)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Feature Importance using Mutual Information (mtcars)",
       x = "Feature", y = "Mutual Information") +
  theme_minimal() + theme( panel.background = element_rect(fill = "white", color = NA), plot.background = element_rect(fill = "white", color = NA) )

print("Selected features:")
print(selected_features)