# Cluster Analysis

# Hierarchical Clustering (Single Linkage)

#Using iris dataset
data(iris)
iris_Data <- iris[,-5]
iris_scaled <- scale(iris_Data)

dist_matrix <- dist(iris_scaled, method= "euclidean")

print(as.matrix(dist_matrix)[1:5,1:5])

hc_single <- hclust(dist_matrix,method = "single")

plot(hc_single, main = "Dendrogram - Single Linkage",
     xlab = "",
     sub = "",
     cex = 0.6)

clusters <- cutree(hc_single, k=3)

print(table(clusters))

#Compare with actual species (Helps you see: how well clustering matches real classes)

print(table(clusters, iris$Species))

plot(iris$Sepal.Length, iris$Sepal.Width,
     col = clusters,
     pch = 19,
     xlab = "Sepal Length",
     ylab = "Sepal Width",
     main = "Cluster Visualization (Single linkage)")

#Select 30 random observations

set.seed(1)
sample_index <- sample(1:150,30)
sample_data <- iris_scaled[sample_index,]

dist_matrix <- dist(sample_data, method = "euclidean")

hc_single <- hclust(dist_matrix, method = "single")

plot(hc_single,
     main = "Dendrogram - 30 observations (single linkage)",
     xlab = "",
     sub = "",
     cex = 0.8)

rect.hclust(hc_single, k=3, border = "red")

#Hierarchical clustering (Complete Linkage)

hc_complete <- hclust(dist_matrix, method = "complete")

plot(hc_complete, main = "Dendrogram - Single Linkage",
     xlab = "",
     sub = "",
     cex = 0.6)
clusters <- cutree(hc_complete, k=3)

print(table(clusters))
print(table(clusters, iris$Species))

plot(iris$Sepal.Length, iris$Sepal.Width,
     col = clusters,
     pch = 19,
     xlab = "Sepal Length",
     ylab = "Sepal Width",
     main = "Cluster Visualization (Single linkage)")


#Practice 
#q1 

install.packages("rattle")
library(rattle)
data(wine)

wine_data <- wine[,-1]

view(wine_data)

wine_scaled <- scale(wine_data)

dist_matrix <- dist(wine_scaled, method = "euclidean")
hc_single <- hclust(dist_matrix, method = "single")

plot(hc_single,
     main = "Dendrogram Single linkage",
     xlab ="",
     sub = "",
     cex = 0.6)

clusters_single <- cutree(hc_single, k= 3)
print(table(clusters_single))

hc_complete <- hclust(dist_matrix,method = "complete")
plot(hc_complete,
     main = "Dendrogram - Complete linkage",
     xlab = "",
     sub = "",
     cex = 0.6)

clusters_complete <- cutree(hc_complete, k= 3)     
print((clusters_complete))


#q2

data(USArrests)

View(USArrests)

us_data <- USArrests

us_scaled <- scale(us_data)

dist_matrix <- dist(us_scaled, method = "euclidean")

hc_single <- hclust(dist_matrix, method = "single")

plot(hc_single,
     main = "Dendrogram - Single Linkage",
     xlab = "",
     sub = "",
     cex = 0.6)

clusters_single <- cutree(hc_single, k = 3)

print(table(clusters_single))

print(clusters_single)

hc_complete <- hclust(dist_matrix, method = "complete")

plot(hc_complete,
     main = "Dendrogram - Complete Linkage",
     xlab = "",
     sub = "",
     cex = 0.6)

clusters_complete <- cutree(hc_complete, k = 3)

print(table(clusters_complete))
