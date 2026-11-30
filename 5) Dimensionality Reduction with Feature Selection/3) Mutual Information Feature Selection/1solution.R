# Importing necessary libraries
library(ggplot2)

# Load dataset and define target/features
data(mtcars)
y <- factor(mtcars$am, labels = c("Automatic", "Manual"))
X <- subset(mtcars, select = -am)

# Mutual Information (from scratch)
mutual_info <- function(x, y, nbins = 5) {
  qs <- unique(quantile(x, probs = seq(0, 1, length.out = nbins + 1), na.rm = TRUE))
  if (length(qs) < 3) return(0)
  x_binned <- cut(x, breaks = qs, include.lowest = TRUE, right = TRUE)
  tbl   <- table(x_binned, y)
  joint <- prop.table(tbl)
  px    <- rowSums(joint)
  py    <- colSums(joint)
  mi <- 0
  for (i in seq_along(px)) for (j in seq_along(py)) {
    if (joint[i, j] > 0) mi <- mi + joint[i, j] * log(joint[i, j] / (px[i] * py[j]))
  }
  mi
}

# Runnable as-is (no TODOs): compute and plot
scores <- sapply(X, mutual_info, y = y, nbins = 5)
mi_df <- data.frame(Feature = names(scores), MI = as.numeric(scores))
mi_df_sorted <- mi_df[order(-mi_df$MI), ]

plot <- ggplot(mi_df_sorted, aes(x = reorder(Feature, MI), y = MI)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = round(MI, 3)), hjust = -0.2, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(title = "Feature Importance using Mutual Information (mtcars)",
       x = "Feature", y = "Mutual Information") +
  theme_minimal() + theme( panel.background = element_rect(fill = "white", color = NA), plot.background = element_rect(fill = "white", color = NA) )
  print(mi_df_sorted)
  print(plot)