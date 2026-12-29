# 04_kmeans.R - group the ads without using the class (needs 01 and 02 first)
library(cluster)

# scale() gives every column mean 0 and standard deviation 1, so that every
# variable has the same weight in the distances
x <- scale(model_data[numeric_columns])

# ---- Try 2, 3, 4 and 5 clusters ----
cluster_counts <- 2:5
set.seed(123)   # kmeans starts from random points
models <- lapply(cluster_counts, function(k) {
  kmeans(x, centers = k, nstart = 25, iter.max = 50)
})
names(models) <- paste0("k", cluster_counts)

# Average silhouette: near 1 = clear clusters, near 0 = clusters overlap.
# It needs the distance between every two ads, so a sample of 3000 is used.
sample_rows <- sample(nrow(x), 3000)
distances <- dist(x[sample_rows, ])
average_silhouette <- function(model) {
  mean(silhouette(model$cluster[sample_rows], distances)[, "sil_width"])
}

# Percent of fake ads in the cluster that has the most fake ads
highest_fake <- function(model) {
  max(100 * tapply(data$class == "Fake", model$cluster, mean))
}

kmeans_comparison <- data.frame(
  k = cluster_counts,
  Explained_percent = round(sapply(models, function(m) 100 * m$betweenss / m$totss), 1),
  Silhouette = round(sapply(models, average_silhouette), 3),
  Highest_fake_percent = round(sapply(models, highest_fake), 1),
  Sizes = sapply(models, function(m) paste(sort(m$size, decreasing = TRUE), collapse = ", ")))
save_table(kmeans_comparison, "kmeans_comparison")
print(kmeans_comparison, row.names = FALSE)

# ---- Cluster plots ----
save_plot("kmeans_clusters", width = 11, height = 10, draw = function() {
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
  point_colors <- c("#1F5557", "#D2432E", "#D9A33B", "#6C6A9C", "#1A1A1A")
  for (k in cluster_counts) {
    clusters <- models[[paste0("k", k)]]$cluster[sample_rows]
    clusplot(x[sample_rows, ], clusters, color = TRUE, shade = FALSE,
             labels = 0, lines = 0, cex = 0.5, col.p = point_colors[clusters],
             sub = "", main = paste("The clusters overlap with k =", k))
  }
})

# ---- Look inside the 3 clusters ----
model <- models$k3
cluster_vs_class <- table(Cluster = model$cluster, Class = data$class)
cluster_table <- cbind(Cluster = 1:3, as.data.frame.matrix(cluster_vs_class))
cluster_table$Fake_percent <- round(100 * cluster_table$Fake /
                                      (cluster_table$Real + cluster_table$Fake), 1)
save_table(cluster_table, "cluster_vs_class")
print(cluster_table)

# Average of the original values in each cluster
cluster_profile <- aggregate(features[numeric_columns],
                             list(Cluster = model$cluster), mean)
cluster_profile[-1] <- round(cluster_profile[-1], 1)
save_table(cluster_profile, "cluster_profile")
print(cluster_profile)
