sales <- c(5, 10, 11, 13, 15, 35, 50, 55, 72, 92, 204, 215)
k <- 3
equal_frequency <- split(sales, rep(1:k, each = length(sales)/k))
cat("Equal-Frequency Partitioning\n")
for (i in 1:k) {
  cat("Bin", i, ":", equal_frequency[[i]], "\n")
}
breaks <- seq(min(sales), max(sales), length.out = k + 1)
equal_width <- cut(sales, breaks = breaks, include.lowest = TRUE, labels = FALSE)
cat("\nEqual-Width Partitioning\n")
for (i in 1:k) {
  cat("Bin", i, ":", sales[equal_width == i], "\n")
}
set.seed(1)
result <- kmeans(sales, centers = c(15, 70, 210), iter.max = 100)
cat("\nClustering using K-Means\n")
for (i in 1:k) {
  cat("Cluster", i, ":", sort(sales[result$cluster == i]), "\n")
}
cat("\nCluster Centroids:\n")
print(result$centers)


