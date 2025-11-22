library(data.table)
library(Rtsne)
library(ggplot2)
library(caret)
library(ggplot2)
library(ClusterR)
library(devtools)
library(ggbiplot)


# load in data 
data<-fread("./project/volume/data/raw/data.csv")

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


# see a biplot 
biplot(pca, choices = c(1,2), cex = c(0.0001, 1))
biplot(pca, choices = c(2,3), cex = c(0.0001, 1))
biplot(pca, choices = c(3,4), cex = c(0.0001, 1))
biplot(pca, choices = c(1,4), cex = c(0.0001, 1))

# Custom biplot using ggbiplot()
# PC1 to PC2
OTw_biplot = ggbiplot(pcobj = pca,
                  choice = c(1,2),
                  labels.size = 2,
                  varname.abbrev = TRUE,
                  varname.size = 7
)         + labs(title = "PC1 vs. PC2")
OTw_biplot

#PC2 to PC3
TwTh_biplot = ggbiplot(pcobj = pca,
                      choice = c(2,3),
                      labels.size = 2,
                      varname.abbrev = TRUE,
                      varname.size = 7
)         + labs(title = "PC2 vs. PC3")
TwTh_biplot

#PC3 to PC4
ThF_biplot = ggbiplot(pcobj = pca,
                      choice = c(3,4),
                      labels.size = 2,
                      varname.abbrev = TRUE,
                      varname.size = 7
)         + labs(title = "PC3 vs. PC4")
ThF_biplot

#PC1 to PC3
OTh_biplot = ggbiplot(pcobj = pca,
           choice = c(1,3),
           labels.size = 2,
           varname.abbrev = TRUE,
           varname.size = 7
)         + labs(title = "PC1 vs. PC3")
OTh_biplot

#PC1 to PC4
OF_biplot = ggbiplot(pcobj = pca,
                       choice = c(1,4),
                       labels.size = 2,
                       varname.abbrev = TRUE,
                       varname.size = 7
)         + labs(title = "PC1 vs. PC4")
OF_biplot

#PC2 to PC4
TuF_biplot = ggbiplot(pcobj = pca,
                      choice = c(2,4),
                      labels.size = 2,
                      varname.abbrev = TRUE,
                      varname.size = 7
)         + labs(title = "PC2 vs. PC4")
TuF_biplot


# use the unclass() function to get the data in PCA space
pca_dt<-data.table(unclass(pca)$x)
