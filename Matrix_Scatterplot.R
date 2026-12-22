# Part 1 - Step 6: Matrix scatterplot.
source("DataCleaning.R")
library(car)
dir.create("Results", showWarnings = FALSE)

# Split the ten measurements into two readable groups.
pdf("Results/Matrix_Scatterplot.pdf", width = 11, height = 9)

scatterplotMatrix(numericData[, c("AGE", "BMI", "HbA1c", "Urea", "Cr")],
                  main = "Age, BMI, HbA1c and renal measurements",
                  smooth = FALSE)

scatterplotMatrix(numericData[, c("Chol", "TG", "HDL", "LDL", "VLDL")],
                  main = "Relationships between lipid measurements",
                  smooth = FALSE)

dev.off()
