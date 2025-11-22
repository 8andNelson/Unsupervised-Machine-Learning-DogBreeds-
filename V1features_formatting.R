library(data.table)
library(caret)

submit <- fread("./project/volume/data/raw/example_Sub.csv")
data <- fread("./project/volume/data/raw/data.csv")
  
standardData <- data

# Clean Data
# Feature: standardize entries by having the table showcase the difference instead of total value
id <- standardData$id
standardData$id <- NULL
standardData[, count := .I]


subtractMin <- function(dt) {
  dt[] <- lapply(dt, function(col) col - min(col, na.rm = TRUE))
  return(dt)
}

standardData <- subtractMin(standardData) + 1


standardData[, sort(count, decreasing = FALSE)]
standardData$id <- data$id
standardData$count <- NULL

fwrite(standardData, "./project/volume/data/interim/data.csv")

# Step 1: Cluster based analysis (Project 2)
  # Gives us a submission 
  # pca is a good start to cluster analysis but there is another step
      # We want to redraw the 2D space on the biplot of pca
# Step 2: Use kaggle dataset to reorganize the submission file to solve nomenclature
  # No real way to know that my sample1 is the same as the professors sample 1


