library(data.table)
library(caret)
library(ClusterR)

# load in data 
data<-fread("./project/volume/data/interim/data.csv")
submit <- fread("./project/volume/data/raw/example_Sub.csv")
  
# Cleanup to fit model
id <- data$id
data$id <- NULL

scaledData <- scale(data)

# Fit model
gmm_model <- GMM(scaledData, gaussian_comps = 4, 
                 dist_mode = "maha_dist", 
                 seed_mode = "random_subset", 
                 km_iter = 10, 
                 em_iter = 5, 
                 verbose = TRUE, 
                 var_floor = 1e-10, 
                 seed = 1,
                 full_covariance_matrices = FALSE)

# Analyze gmm model
gmm_model
summary(gmm_model)

saveRDS(gmm_model, "./project/volume/models/gmm_model")

gmm_model$Log_likelihood

gmm_model$weights
