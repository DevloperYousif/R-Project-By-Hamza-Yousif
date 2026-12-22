# Part 1 - Step 4: Data visualization.
source("DataCleaning.R")
library(ggplot2)
dir.create("Results", showWarnings = FALSE)

# 1. Histograms for all numerical measurements.
pdf("Results/01_Histograms.pdf", width = 10, height = 8)
par(mfrow = c(2, 2))
for (column in names(numericData)) {
  hist(numericData[[column]],
       main = paste("Distribution of", column),
       xlab = column, ylab = "Frequency",
       col = "skyblue", border = "white", breaks = 10)
}
dev.off()

# 2. Two-variable histograms (2D histograms).
# Five pairs cover all ten numerical measurements.
variablePairs <- list(c("AGE", "BMI"), c("Urea", "Cr"),
              c("HbA1c", "TG"), c("Chol", "HDL"),
              c("LDL", "VLDL"))

pdf("Results/02_Two_Variable_Histograms.pdf", width = 9, height = 7)
for (pair in variablePairs) {
  pairData <- data.frame(X = numericData[[pair[1]]],
                         Y = numericData[[pair[2]]])
  p <- ggplot(pairData, aes(x = X, y = Y)) +
    geom_bin2d(bins = 15) +
    scale_fill_gradient(low = "lightblue", high = "navy") +
    labs(title = paste(pair[1], "and", pair[2]),
         x = pair[1], y = pair[2], fill = "Count") +
    theme_minimal()
  print(p)
}
dev.off()

# 3. Boxplots for all numerical measurements.
pdf("Results/03_Boxplots.pdf", width = 10, height = 8)
par(mfrow = c(2, 2))
for (column in names(numericData)) {
  boxplot(numericData[[column]],
          main = paste("Boxplot of", column),
          ylab = column, col = "skyblue")
}
dev.off()

# 4. Pie charts for the two categorical variables.
pdf("Results/04_Pie_Charts.pdf", width = 10, height = 6)
par(mfrow = c(1, 2))
for (column in c("Gender", "CLASS")) {
  counts <- table(dataclean[[column]])
  percentage <- round(prop.table(counts) * 100, 1)
  labels <- paste(names(counts), percentage, "%")
  pie(counts, labels = labels,
      main = paste(column, "distribution"),
      col = c("skyblue", "orange", "tomato"))
}
dev.off()

# 5. Percentile plots for all numerical measurements.
pdf("Results/05_Percentile_Plots.pdf", width = 10, height = 8)
par(mfrow = c(2, 2))
percentiles <- seq(0, 1, by = 0.01)
for (column in names(numericData)) {
  values <- quantile(numericData[[column]], probs = percentiles)
  plot(percentiles * 100, values, type = "l",
       main = paste("Percentile plot of", column),
       xlab = "Percentile (%)", ylab = column,
       col = "blue", lwd = 2)
}
dev.off()

# Additional comparison: age distribution by diabetes class.
pdf("Results/06_Age_by_Class.pdf", width = 11, height = 5)
par(mfrow = c(1, 3))
for (group in levels(dataclean$CLASS)) {
  hist(dataclean$AGE[dataclean$CLASS == group],
       main = paste("CLASS", group), col = "skyblue",
       xlab = "Age (years)", ylab = "Frequency",
       breaks = seq(20, 80, 5))
}
dev.off()

message("All visualization PDFs are saved in the Results folder.")
