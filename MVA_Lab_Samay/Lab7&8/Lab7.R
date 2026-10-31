#PCA

install.packages("readxl")
install.packages("ggplot2")
install.packages("factoextra")

library(readxl)
library(ggplot2)
library(factoextra)

PCA_data <- read_excel("C:/Users/maths/Desktop/957015/MVA_Lab_Samay/Lab7&8/PCA Data .xls")

View(
  PCA_data
)

data <- data.frame(PCA_data)

data_numeric <- data[,-1]

data_scaled <- scale(data_numeric)

pca_result <- prcomp(data_scaled, center = TRUE, scale. = TRUE)

summary(pca_result)

eigenvalues <- pca_result$sdev^2
print(eigenvalues)

prop_var <- eigenvalues/sum(eigenvalues)
print(prop_var)

scores <- pca_result$x
print(scores)

fviz_eig(pca_result, addlabels = TRUE)

fviz_pca_biplot(pca_result, col.ind = "cos2", gradient.cols = c("blue","yellow","red"),
                repel = TRUE)
## Practice Questions

#q1
# 1. Load Iris dataset



library(factoextra)

PCA_data_1 <- iris
View(PCA_data_1)

data <- data.frame(PCA_data_1)

# Select numerical columns
data_numeric <- data[, 1:4]

# Standardize the data
data_scaled <- scale(data_numeric)

# Perform PCA
pca_result1 <- prcomp(data_scaled, center = TRUE, scale. = TRUE)

# PCA Summary
summary(pca_result1)

# Eigenvalues
eigenvalues <- pca_result1$sdev^2
print(eigenvalues)

# Proportion of variance explained
prop_var <- eigenvalues / sum(eigenvalues)
print(prop_var)

# Loadings
loadings <- pca_result1$rotation
print(loadings)

# PCA Scores
scores <- pca_result1$x
head(scores)

# Scree Plot
fviz_eig(pca_result1, addlabels = TRUE)

# PCA Biplot
fviz_pca_biplot(pca_result1,
                repel = TRUE,
                col.var = "red",
                col.ind = "blue")

# Variables Plot
fviz_pca_var(pca_result1,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE)

# Individuals Plot
fviz_pca_ind(pca_result1,
             col.ind = "cos2",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE)

#q2
Pizza_Data <- read_excel("C:/Users/maths/Desktop/957015/MVA_Lab_Samay/Lab7&8/Pizza Data Set.xlsx")

View(Pizza_Data)

data <- data.frame(Pizza_Data)

data_numeric <- data[, -1]

data_scaled <- scale(data_numeric)

pca_result <- prcomp(data_scaled,
                     center = TRUE,
                     scale. = TRUE)

summary(pca_result)

eigenvalues <- pca_result$sdev^2
print(eigenvalues)

prop_var <- eigenvalues / sum(eigenvalues)
print(prop_var)

loadings <- pca_result$rotation
print(loadings)

scores <- pca_result$x
head(scores)

fviz_eig(pca_result, addlabels = TRUE)

fviz_pca_biplot(pca_result,
                repel = TRUE,
                col.var = "red",
                col.ind = "blue")

fviz_pca_var(pca_result,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE)


