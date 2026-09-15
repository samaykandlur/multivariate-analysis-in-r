#Lab 2 | 240957015 | Samay Kandlur
install.packages("GGally")
install.packages("corrplot")
library(corrplot)
library(GGally)

#loading dataset
data(iris)
"iris"

head(iris)

tail(iris)

View(iris)

#Structure
str(iris)

# Dimensions 
dim(iris)

#variable names 
names(iris)

#summary stats
summary(iris)

#Descriptive Stats

#mean
colMeans(iris[,1:4])

#median
apply(iris[,1:4],2,median)

#Standard Deviation

#Std 
apply(iris[,1:4],2,sd)

#Variance
apply(iris[,1:4],2,var)

#minimum
apply(iris[,1:4],2,min)

#Max
apply(iris[,1:4],2,max)

# Covariance Matrix
covM <- cov(iris[,1:4])
covM

#Correlation Matrix
corM <- cor(iris[,1:4])

#Scatter Plot

plot(iris$Sepal.Length,
     iris$Petal.Length,
     col = iris$Species,
     pch = 19,
     xlab = "Sepal Length (cm)",
     ylab = "Petal Length (cm)",
     main = "Scatter Plot")

# Enhanced Scatter plot Matrix

ggpairs(iris, aes(color = Species))


#Correlation Heatmap

corrplot(corM,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         t1.col ="black",
         t1.srt = 45)


# Histogram

par(mfrow = c(2,3))

hist(iris$Sepal.Length,
     col="skyblue",
     main="Sepal Length",
     xlab = "Sepal Length")

hist(iris$Sepal.Width,
     col="skyblue",
     main="Sepal Width",
     xlab = "Sepal Width")

hist(iris$Petal.Length,
     col="skyblue",
     main="Petal Length",
     xlab = "Petal Length")

hist(iris$Petal.Width,
     col="skyblue",
     main="Petal Width",
     xlab = "Petal Width")

#BOX plot
par(mfrow=c(1,1))

boxplot(iris[,1:4],
        col="lightyellow",
        main= "Boxplots of Iris Variables",
        ylab="measurement (cm)")

#Species-wise Boxplot
boxplot(Sepal.Length~Species,
        data = iris,
        col = c("red","green","blue"),
        main = "Sepal Len by Species",
        xlab = "species",
        ylab = "Sepal Len")

# Species-wise Scatter plot

plot(iris$Petal.Length,
     iris$Petal.Width,
     col=iris$Species,
     pch = 19,
     xlab = "Petal Len",
     ylab = "Petal Wid",
     main = "Petal len vs Petal width")

legend("topleft",
       legend = levels(iris$Species),
       col=1:3,
       pch = 19)

#Pairwise 
#Correlation Values

round(corM, 3)

#Covariance Values
round(covM, 3)

#Practice Questions

# 1. Load the dataset n view
data(mtcars)
View(mtcars)

# 2. Display the first 6 observations
head(mtcars)

# 3. Display structure and dimensions
str(mtcars)
dim(mtcars)

# 4. Compute mean, median, std, var, min, and max of mgp, disp, hp, wt
variables <- c("mpg","disp","hp","wt")

apply(mtcars[,variables],2,mean)
apply(mtcars[,variables],2,median)
apply(mtcars[,variables],2,sd)
apply(mtcars[,variables],2,var)
apply(mtcars[,variables],2,min)
apply(mtcars[,variables],2,max)

apply(mtcars[,1:4],2,mean)
apply(mtcars[,1:4],2,median)
apply(mtcars[,1:4],2,sd)
apply(mtcars[,1:4],2,var)
apply(mtcars[,1:4],2,min)
apply(mtcars[,1:4],2,max)

# 5. Compute covar matrix and corrl matrix

covMatrix <- cov(mtcars[,1:4])
corMatrix <- cor(mtcars[,1:4])

covMatrix
corMatrix

# 6. Plots:
#Scatter plot: wt vs mpg

plot(mtcars$wt,
     mtcars$mpg,
     pch = 19,
     xlab = "WT",
     ylab = "MPG",
     main = "WT vs MPG")

#Scatter plot matrix of selected variables

variables <- c("mpg", "disp", "hp", "wt")

pairs(mtcars[, variables],
      main = "Scatter Plot Matrix",
      pch = 19,
      col = "blue")

# Correlation heatmap
corrplot(corMatrix,
         method = "color",
         type = "upper",
         addCoef.col = "white"
         )

# Histogram of Values selected: mpg, cyl and hp

hist(mtcars$mpg,
     col="skyblue",
     main="Mpg",
     xlab = "Mpg")
hist(mtcars$cyl,
     col="skyblue",
     main="cyl",
     xlab = "cyl")
hist(mtcars$hp,
     col="skyblue",
     main="hp",
     xlab = "hp")

# boxplot of mtcar variables- mpg and hp
boxplot(mtcars[,1],
        col="lightyellow",
        main= "Boxplot of mpg",
        ylab="mpg")

boxplot(mtcars[,4],
        col="lightyellow",
        main= "Boxplot of hp",
        ylab="hp")

# 7. 