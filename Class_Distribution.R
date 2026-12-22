# Part 1 - Step 2: Class distribution.
source("DataCleaning.R")

# CLASS has three levels: N, P, Y.
dataclean$CLASS <- as.factor(dataclean$CLASS)
print(levels(dataclean$CLASS))
print(summary(dataclean$CLASS))

# Calculate class counts and percentages.
classCount <- table(dataclean$CLASS)
classPercentage <- round(prop.table(classCount) * 100, 2)
print(classCount)
print(classPercentage)

classDistribution <- data.frame(
  CLASS = names(classCount),
  Count = as.vector(classCount),
  Percentage = as.vector(classPercentage)
)

dir.create("Results", showWarnings = FALSE)
write.csv(classDistribution, "Results/Class_Distribution.csv", row.names = FALSE)
print(classDistribution)
