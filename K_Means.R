# Part 2 - K-means clustering.
source("DataCleaning.R")
library(cluster)
dir.create("Results", showWarnings = FALSE)

# Standardize numerical measurements for fair distance calculation.
# Do not use ID, No_Pation or CLASS as clustering inputs.
x <- scale(numericData)

# Try 2, 3, 4 and 5 clusters.
set.seed(123)
clusterResults <- data.frame(K = 2:5,
                             WithinSS = NA_real_,
                             Silhouette = NA_real_)
clusterModels <- list()
distanceMatrix <- dist(x)

pdf("Results/K_Means_Clusters.pdf", width = 10, height = 8)
for (k in 2:5) {
  model <- kmeans(x, centers = k, nstart = 25, iter.max = 100)
  clusterModels[[as.character(k)]] <- model
  clusterResults$WithinSS[clusterResults$K == k] <- model$tot.withinss
  clusterResults$Silhouette[clusterResults$K == k] <-
    mean(silhouette(model$cluster, distanceMatrix)[, 3])

  clusplot(x, model$cluster,
           color = TRUE, shade = TRUE, labels = 0, lines = 0,
           main = paste("K-means with", k, "clusters"))
}
dev.off()

clusterResults[, -1] <- round(clusterResults[, -1], 3)
rownames(clusterResults) <- NULL
print(clusterResults)
write.csv(clusterResults, "Results/K_Means_Comparison.csv", row.names = FALSE)

# Compare the values of K using the elbow and silhouette plots.
pdf("Results/K_Means_Evaluation.pdf", width = 10, height = 5)
par(mfrow = c(1, 2))
plot(clusterResults$K, clusterResults$WithinSS, type = "b",
     main = "Within-cluster variation", xlab = "Number of clusters",
     ylab = "Total within-cluster SS")
plot(clusterResults$K, clusterResults$Silhouette, type = "b",
     main = "Average silhouette", xlab = "Number of clusters",
     ylab = "Silhouette score")
dev.off()

# Compare K = 3 with the actual class labels after clustering.
model <- clusterModels[["3"]]
print(model$size)
clusterClassTable <- table(CLASS = dataclean$CLASS,
                           Cluster = model$cluster)
print(clusterClassTable)
write.csv(as.data.frame.matrix(clusterClassTable),
          "Results/K3_Class_Comparison.csv")
