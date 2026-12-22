# Part 1 - Step 1: Read and clean the original dataset.
data <- read.csv("diabetes_unclean.csv", stringsAsFactors = FALSE)
dataclean <- data

# Understand the raw dataset.
print(dim(data))
print(names(data))
str(data)
print(head(data))
print(summary(data))

# Check missing values.
print(any(is.na(dataclean)))
print(sum(is.na(dataclean)))
print(colSums(is.na(dataclean)))
print(round(colMeans(is.na(dataclean)) * 100, 2))

# Standardize categorical values.
dataclean$Gender <- toupper(trimws(dataclean$Gender))
dataclean$CLASS <- toupper(trimws(dataclean$CLASS))
print(unique(dataclean$Gender))
print(unique(dataclean$CLASS))

# Check which classes contain incomplete records.
print(table(dataclean$CLASS, !complete.cases(dataclean)))

# Remove rows with missing values.
# The raw dataset has only 15 incomplete records, all in CLASS Y.
dataclean <- na.omit(dataclean)
print(dim(dataclean))

# Check and remove exact duplicate rows.
print(sum(duplicated(dataclean)))
print(dataclean[duplicated(dataclean), ])
dataclean <- dataclean[!duplicated(dataclean), ]

# Repeated identifiers are checked, not automatically deleted.
print(sum(duplicated(dataclean$ID)))
print(sum(duplicated(dataclean$No_Pation)))

# Validate category values and convert them to factors.
print(sort(unique(dataclean$AGE)))
print(unique(dataclean$Gender))
print(unique(dataclean$CLASS))
stopifnot(all(dataclean$Gender %in% c("F", "M")))
stopifnot(all(dataclean$CLASS %in% c("N", "P", "Y")))
dataclean$Gender <- as.factor(dataclean$Gender)
dataclean$CLASS <- as.factor(dataclean$CLASS)

# Select numeric measurements, excluding identifiers.
numericData <- dataclean[, sapply(dataclean, is.numeric)]
numericData <- numericData[, !names(numericData) %in% c("ID", "No_Pation")]

# Identify potential outliers and non-positive measurements.
# Keep them until there is evidence that they are incorrect.
outlierCount <- sapply(numericData, function(x) length(boxplot.stats(x)$out))
print(outlierCount)
print(sapply(numericData, function(x) sum(x <= 0)))

# Final validation. Keep the cleaned data in memory.
print(dim(dataclean))
print(sum(is.na(dataclean)))
print(sum(duplicated(dataclean)))
stopifnot(!anyNA(dataclean))
stopifnot(sum(duplicated(dataclean)) == 0)
str(dataclean)
