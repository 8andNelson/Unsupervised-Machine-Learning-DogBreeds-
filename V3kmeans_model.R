library(data.table)
library(caret)
library(ggplot2)

# load in data 
data<-fread("./project/volume/data/interim/data.csv")
submit <- fread("./project/volume/data/raw/example_Sub.csv")

standardData <- data

# Cleanup to fit model
standardData$id <- NULL

scaledData <- scale(standardData)

standardData$id <- data$id

# K means model
set.seed(40)
kmeans_model <- kmeans(scaledData, centers = 4, nstart = 25)

# visualize model
table(kmeans_model$cluster)
table(kmeans_model)

# add to dataset
breed_map <- c("breed_1", "breed_2", "breed_3", "breed_4")
breed_labels <- factor(kmeans_model$cluster, levels = 1:4, labels = breed_map)
standardData 

#PCA variable selection
pca <- prcomp(scaledData, center=TRUE, scale=TRUE)
pca_data <- data.frame(pca$x[, 1:2], breed = data$predicted_breed)

# Fit model
gmm_model <- Mclust(pca_data, G = 4)

# Analyze gmm model
gmm_model
summary(gmm_model)
saveRDS(gmm_model, "./project/volume/models/gmm_model")

# The responsibilities for each observation in each cluster
# 'z' is a matrix of probabilities for each data point across clusters
probabilities <- gmm_model$z

# Normalize the responsibilities (make sure they sum to 1 across each row)
probabilities <- t(apply(probabilities, 1, function(x) x / sum(x)))
probabilities <- round(probabilities, 2)

# Add the normalized probabilities as new columns to the dataset
standardData$id <- data$id
standardData <- cbind(standardData, probabilities)
colnames(standardData)[(ncol(standardData) - 3):ncol(standardData)] <- paste("breed_", 1:4, sep = "_")

# format submission
submit$breed_1 <- standardData$breed__1
submit$breed_2 <- standardData$breed__2
submit$breed_3 <- standardData$breed__3
submit$breed_4 <- standardData$breed__4

fwrite(submit, "./project/volume/data/processed/submit")
