library(data.table)
library(Rtsne)
library(ggplot2)
library(caret)
library(ggplot2)
library(ClusterR)
library(devtools)
library(ggbiplot)

# load in data 
data<-fread("./project/volume/data/interim/data.csv")
submit<-fread("./project/volume/data/raw/example_sub.csv")

# Remove id to make all variables numeric
id <- data$id
data$id <- NULL

# do a pca
pca<-prcomp(data)


# look at the percent variance explained by each pca
# screeplot tells us which pca components are useful. Greatest variance. There are 4 significant pca components
screeplot(pca)


# look at the rotation of the variables on the PCs
pca


# see the values of the scree plot in a table 
summary(pca)


# see a  biplot of the first 2 PCs
biplot(pca)


# use the unclass() function to get the data in PCA space
pca_dt<-data.table(unclass(pca)$x)
pca_dtSelect <- pca_dt[, .(PC1, PC2, PC3, PC4)]




# Laurens van der Maaten page on t-SNE author of original t-SNE paper
#https://lvdmaaten.github.io/tsne/

# distill.pub guide on using t-SNE effectivly
#https://distill.pub/2016/misread-tsne/

# response to distill.pub article with discussion of practical application of t-SNE
#https://towardsdatascience.com/how-to-tune-hyperparameters-of-tsne-7c0596a18868




# run t-sne on the PCAs, note that if you already have PCAs you need to set pca=F or it will run a pca again. 
# pca is built into Rtsne, ive run it seperatly for you to see the internal steps
# Perplexity 
    # Considered loosely, it can be thought of as the balance between preserving the global and the local structure of the data
    # A more direct way to think about perplexity is that it is the continuous analogy to the number of nearest neighbors for which we will preserve distances.

tsne<-Rtsne(pca_dt,pca = F,perplexity=30,check_duplicates = F)

saveRDS(tsne,"./project/volume/models/tsnePerp=30.model")
# grab out the coordinates  (Gives the new position of points that exists in tsne space)
tsne_dt<-data.table(tsne$Y)

# plot, note that in this case I have access to party so I can see that it seems to have worked, You do not have access
# to species so you will just be plotting in black to see if there are groups. 
ggplot(tsne_dt,aes(x=V1,y=V2))+geom_point()



# use a gaussian mixture model to find optimal k and then get probability of membership for each row to each group

# this fits a gmm to the data for all k=1 to k= max_clusters, we then look for a major change in likelihood between k values
k_bic<-Optimal_Clusters_GMM(tsne_dt[,.(V1,V2)],max_clusters = 10,criterion = "BIC")

# now we will look at the change in model fit between successive k values
delta_k<-c(NA,k_bic[-1] - k_bic[-length(k_bic)])

# I'm going to make a plot so you can see the values, this part isnt necessary
del_k_tab<-data.table(delta_k=delta_k,k=1:length(delta_k))

# plot 
ggplot(del_k_tab,aes(x=k,y=-delta_k))+geom_point()+geom_line()+
  scale_x_continuous(breaks = scales::pretty_breaks(n = 10))+
  geom_text(aes(label=k),hjust=0, vjust=-1)


# Forcing decimal notation
options(scipen = 999)


opt_k<-4
# now we run the model with our chosen k value
gmm_data<-GMM(tsne_dt[,.(V1,V2)],opt_k)

# the model gives a log-likelihood for each datapoint's membership to each cluster, me need to convert this 
# log-likelihood into a probability

l_clust<-gmm_data$Log_likelihood^10

l_clust<-data.table(l_clust)

net_lh<-apply(l_clust,1,FUN=function(x){sum(1/x)})

cluster_prob<-1/l_clust/net_lh

# we can now plot to see what each cluster looks like
# Cluster 1
tsne_dt$Cluster_1_prob<-cluster_prob$V1
ggplot(tsne_dt,aes(x=V1,y=V2,col=Cluster_1_prob))+geom_point()
# Cluster 2
tsne_dt$Cluster_2_prob<-cluster_prob$V2
ggplot(tsne_dt,aes(x=V1,y=V2,col=Cluster_2_prob))+geom_point()
# Cluster 3
tsne_dt$Cluster_3_prob<-cluster_prob$V3
ggplot(tsne_dt,aes(x=V1,y=V2,col=Cluster_3_prob))+geom_point()
# Cluster 4
tsne_dt$Cluster_4_prob<-cluster_prob$V4
ggplot(tsne_dt,aes(x=V1,y=V2,col=Cluster_4_prob))+geom_point()



# Format for submission
format <- cluster_prob[, round(.SD, 4), .SDcols = 1:4]

setnames(format, which.max(format[1]), "breed_3")
setnames(format, which.max(format[5]), "breed_2")
setnames(format, which.max(format[6]), "breed_4")
lastCol <- format[, sum(which.max(format[1]), which.max(format[5]), which.max(format[6]))]
lastCol <- 10 - lastCol
setnames(format, lastCol, "breed_1")


submit$breed_1 <- format$breed_1
submit$breed_2 <- format$breed_2
submit$breed_3 <- format$breed_3
submit$breed_4 <- format$breed_4

fwrite(submit, "./project/volume/data/processed/submission.csv")










# Notes 12/3
# Applying Embedding on a High Dimensional Data (Using a 2D setting) [Unpractical for 2D]
    # There are 3 groups (Triangles, Circles, X's)
    # Step 1: Collapse One of the higher dimensions (Pick either x or y axis)
            # In this example collapses the data set from 2D to a linear line
            # Over plots the triangles and Circles' and resolves all X points
            # We lose the ability to resolve Circle and Triangle points
    # Step 2: Each dot will now repel/attract from every other point
            # Can be done by referencing distance matrix (pca_dt)
            # The points repel or attract based off a distance that starts small and increases
                # If the distance starting at one point touches another point than it will attract
            # So at the start the distance is so small that everything is repelling
    # Step 3: Repeat until an equilibrium is met. The repel and attractive forces neutralize each other
            # Through repetition the Triangles should attract each other and the Circles should attract each other
            # Results in 3 groups that are only 1 element and brings the dimension down to 2D or 3D to allow us to visualize the data
            # Eventually the distance of repel/attraction will become so large that everything attracts

# Important Note: Conclusions 
  # The absolute distance between different elements is no longer correlated to the original distance
    # Technique designed to recreate the structure of high dimensional space
    # But gives up the distance of points from the original high dimensional data
  # Not beneficial to apply clustering in PCA space
    # Embedding allows us to analyze across multiple PCA's.
  # Distance of repel/attraction
    # Think of repetition as focusing a microscope. At the start it will be looking at the top layer and be unfocused
    # As you adjust it will get clearer however if you just keep adjusting the scope will focus at the bottom of the layer and be unfocused again
    # Embedding is looking for the sweet spot just like a microscope tries to find the perfect adjustment to be focused