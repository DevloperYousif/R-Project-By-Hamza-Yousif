# Part 3 - Compare four classification algorithms.
source("DataCleaning.R")
library(e1071)
library(rpart)
library(class)
dir.create("Results", showWarnings = FALSE)

# Prepare the same ten numerical predictors for all four models.
# CLASS is the target; ID and No_Pation are not model inputs.
modelData <- data.frame(numericData, CLASS = dataclean$CLASS)

# Split by patient number, not by individual row.
# This keeps records with the same No_Pation in one split.
set.seed(123)
patientNumbers <- unique(dataclean$No_Pation)
trainPatients <- sample(patientNumbers,
                        size = floor(0.8 * length(patientNumbers)))
trainIndex <- dataclean$No_Pation %in% trainPatients
trainData <- modelData[trainIndex, ]
testData <- modelData[!trainIndex, ]

print(table(trainData$CLASS))
print(table(testData$CLASS))
stopifnot(all(table(trainData$CLASS) > 0))
stopifnot(all(table(testData$CLASS) > 0))

# Scale KNN and SVM predictors using only the training data.
features <- names(numericData)
trainX <- scale(trainData[, features])
testX <- scale(testData[, features],
               center = attr(trainX, "scaled:center"),
               scale = attr(trainX, "scaled:scale"))

# 1. Naive Bayes.
nbModel <- naiveBayes(CLASS ~ ., data = trainData)
nbPrediction <- predict(nbModel, newdata = testData)

# 2. Decision Tree.
treeModel <- rpart(CLASS ~ ., data = trainData, method = "class")
treePrediction <- predict(treeModel, newdata = testData, type = "class")

# 3. K-Nearest Neighbors (KNN).
knnPrediction <- knn(train = trainX, test = testX,
                     cl = trainData$CLASS, k = 5)

# 4. Support Vector Machine (SVM).
svmModel <- svm(x = trainX, y = trainData$CLASS,
                 kernel = "radial", scale = FALSE)
svmPrediction <- predict(svmModel, testX)

# Evaluate multiclass predictions.
# Precision, Recall and F-measure use the average across N, P and Y.
evaluate <- function(actual, predicted) {
  classLevels <- levels(dataclean$CLASS)
  cm <- table(Actual = factor(actual, levels = classLevels),
              Predicted = factor(predicted, levels = classLevels))
  print(cm)

  tp <- diag(cm)
  precision <- ifelse(colSums(cm) == 0, 0, tp / colSums(cm))
  recall <- ifelse(rowSums(cm) == 0, 0, tp / rowSums(cm))
  f1 <- ifelse(precision + recall == 0, 0,
               2 * precision * recall / (precision + recall))
  accuracy <- sum(tp) / sum(cm)

  c(Accuracy = accuracy, Error = 1 - accuracy,
    Precision = mean(precision), Recall = mean(recall),
    F.Measure = mean(f1))
}

# Compare the four models on the same test set.
ML_Results <- rbind(
  "Naive Bayes" = evaluate(testData$CLASS, nbPrediction),
  "Decision Tree" = evaluate(testData$CLASS, treePrediction),
  "KNN" = evaluate(testData$CLASS, knnPrediction),
  "SVM" = evaluate(testData$CLASS, svmPrediction)
)

# Convert all metrics to percentages.
ML_Results <- round(as.data.frame(ML_Results) * 100, 2)
print(ML_Results)
write.csv(ML_Results, "Results/ML_Comparison.csv")

# Save all four confusion matrices in a text file.
sink("Results/Confusion_Matrices.txt")
cat("Naive Bayes\n")
print(table(Actual = testData$CLASS, Predicted = nbPrediction))
cat("\nDecision Tree\n")
print(table(Actual = testData$CLASS, Predicted = treePrediction))
cat("\nKNN\n")
print(table(Actual = testData$CLASS, Predicted = knnPrediction))
cat("\nSupport Vector Machine\n")
print(table(Actual = testData$CLASS, Predicted = svmPrediction))
sink()

# Baseline: predict the most frequent class in the training set.
majorityClass <- names(which.max(table(trainData$CLASS)))
baselineAccuracy <- round(mean(testData$CLASS == majorityClass) * 100, 2)
print(baselineAccuracy)

# Plot accuracy and macro F-measure for comparison.
pdf("Results/ML_Comparison.pdf", width = 10, height = 6)
barplot(t(as.matrix(ML_Results[, c("Accuracy", "F.Measure")])),
        beside = TRUE, col = c("skyblue", "orange"), ylim = c(0, 115),
        main = "Model comparison on the test set",
        ylab = "Percentage", legend.text = c("Accuracy", "Macro F-measure"))
abline(h = baselineAccuracy, col = "gray40", lty = 2)
dev.off()
