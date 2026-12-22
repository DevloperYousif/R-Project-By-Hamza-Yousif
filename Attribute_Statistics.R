# Part 1 - Step 3: Descriptive statistics.
source("DataCleaning.R")

# Calculate the six statistics required by the instructor.
Statistics <- data.frame(
  Min = apply(numericData, 2, min),
  Max = apply(numericData, 2, max),
  Average = apply(numericData, 2, mean),
  Std.Dev = apply(numericData, 2, sd),
  Q1 = apply(numericData, 2, quantile, probs = 0.25),
  Q3 = apply(numericData, 2, quantile, probs = 0.75)
)
Statistics <- round(Statistics, 2)
print(Statistics)

# Save the result. The original dataset is unchanged.
dir.create("Results", showWarnings = FALSE)
write.csv(Statistics, "Results/Attribute_Statistics.csv")
if (interactive()) View(Statistics)
