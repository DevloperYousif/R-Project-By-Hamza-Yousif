# Part 1 - Step 5: Multivariate statistics and correlation matrix.
source("DataCleaning.R")
library(corrplot)
dir.create("Results", showWarnings = FALSE)

# Compare mean measurements by CLASS.
classMeans <- aggregate(numericData,
                        by = list(CLASS = dataclean$CLASS),
                        FUN = mean)
classMeans[, -1] <- round(classMeans[, -1], 2)
print(classMeans)
write.csv(classMeans, "Results/Class_Means.csv", row.names = FALSE)

# Calculate Pearson correlation for all numerical measurements.
corMatrix <- cor(numericData)
print(round(corMatrix, 2))
write.csv(round(corMatrix, 3), "Results/Correlation_Matrix.csv")

# Draw and save the correlation matrix.
pdf("Results/Correlation_Matrix.pdf", width = 10, height = 8)
corrplot(corMatrix, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black",
         tl.cex = 0.9, number.cex = 0.7)
dev.off()
