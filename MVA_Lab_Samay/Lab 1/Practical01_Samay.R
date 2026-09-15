# Samay Kandlur | Lab 1 

x <- c(14,15,16,17)
x

typeof(x)

class(x)

x <- c('hi','hello',20,7)
typeof(x)

class(x)

x <- c(TRUE, FALSE, TRUE, NA)
typeof(x)
class(x)

x <- c(61,4,21,67,89,2)
x

y <- seq(from=1, to=15, by = 0.5)
y

y <- seq(1, 15, by = 0.5)
y

z <- 2:27
z


## Accessing Vector Elements

X <- c(2,15,18,10,12)
X[4]

Y <- c(4,8,12,11,17)
Y[c(4,1)]

Z <- c(15,21,11,41,14,31)
Z[Z>11]

X <- c(2,7,9,7,8,2)
X[3] <- 1
X[2] <- 9
X

y <- c(2,7,9,7,8,2)
y[y>5] <- 10
y

z <- c(2,7,9,7,8,2)
z[c(3,5,1)] <- 22
z

# Sorting elements of Vector 

z <- c(8,2,7,1,11,2)
I = sort(z)
I

D = sort(z, decreasing = TRUE)
D

# Combine more than two vectors into a single vector

x = c(1,2,3)
x

y = c(4,5,6)
y

z = c(x,y)
z

cc <- c(12,7,3,3,8,2)
is.vector(cc)

v = 1.9
v

m= matrix(v,nrow = 3, ncol = 3)
m

as.vector(m) # matrix to vector

## PRACTICE QUESTIONS 
## QUESTION 1 
x <- seq(from=10, to=40, by = 0.5)

summary(x)

#a. Check type of vector
typeof(x)

#b. Arrange vector in decreasing and increasing order
#Increasing
I = sort(x)
I
#Decreasing
D = sort(x,decreasing= TRUE)
D

#c Extract the 4th and 8th term from the vector
x[4]
x[8]

#d Change the 5th, 10th, 7th term to 100, 101, 120
x[5] <- 100
x[10] <- 101
x[7] <- 120
x

#e Discuss descriptive measures for vector (d)
m <- mean(x)
m

#var(x) , summary (x)

## QUESTION 2
#a quit
q()

#b Delete whole console window
# ctrl + L

#c Install package
#install.packages("")

#d call package from lib
#library()

#e Find descriptive measures of data
# mean(x), var(x), summary(x)


#f combine more than 2 vectors into one vector
x = c(1,2,3)
x

y = c(4,5,6)
y

z = c(x,y)
z

#g to run code in console 
# ctrl + enter

#h path to arrange window
# view -> panes -> pane layout

#i path to change font size 
# tools -> global options -> appearance -> adjust the editor font size

#j convert obj to vector\
v = 1:9
v
m = matrix(data = v, nrow = 3, ncol = 3)
m
as.vector(m)

#k to check for existence of a vector in R
is.vector(xy)

#l find out the no of observation in a given vector 
length(xy)

#m to get help 
help(length)


## Matrix

# Create matrix

data = c(2,5,6,8,9,10,12,13,21,22,23,12,44,55,11,10)
data

mat = matrix(data,nrow = 4, ncol = 4)
mat

mat1=matrix(data, nrow=4, ncol=4, byrow=TRUE)
mat1

# Extracting elements 
col1 = mat[,1]
col1

row1 = mat[1,]
row1

submat = mat[3,2]
submat

submat1 = mat[1:3,3:4]
submat1

# Multiplication, transpose, inv

A = mat
B = mat1

C = A%*%B
C

Inv_A = solve(A) #inv
Inv_A

Trps = t(A)
Trps

# Changing row/col names of matrix

rownames(mat) <- c("R1","R2","R3","R4")
mat

colnames(mat) <- c("c1","c2","c3","c4")
mat

## PRACTICE QUESTIONS
#QUESTION 1
data = c(2,5,6,8,9,10,12,13,21,22,23,12,44,55,11,10)


#a Convert data into matrix
matr = matrix(data = data, nrow = 5, ncol = 5)
matr

#b Submatrix of order 4x4 and 3x2

submatr1 =  matr[1:4,1:4]
submatr1

submatr2 = matr[1:3,1:2]
submatr2

#c change col and row names 

rownames(matr) <- c("Row1","Row2","Row3","Row4", "Row5")
matr

colnames(matr) <- c("col1","col2","col3","col4","col5")
matr

#d Find inv, transpose
Inv_matr = solve(matr)
Inv_matr

Trans = t(matr)
Trans

#e Extract 5th col 
col5 = matr[,5]
col5

#f Extract 2nd row of matrix
row2 = matr[2,]
row2

matr

#Multiply matrices
a = matr
b = Inv_matr
c = a%*%b
c

# QUESTION 2
# identity matrix of order 3x3
identity <- diag(3)
identity


# QUESTION 3
data = c(11,2,3,4,5,3,5,2,1,5,6,10,21,2,22,10,33,31,30,25,26,27,14,15)

#descriptive measures for 3rd row of the matrix 

matrr <- matrix(data, nrow = 4, ncol = 6)
matrr

row3 <- mat[3, ]
row3

mean(row3)
var(row3)
summary(row3)


## DATA FRAME

# Create df
x = letters[1:25]
x

y = 1:25
y

z = seq(11,35,1)
z

data = data.frame(x,y,z)
data


# Extract variable 
d1 = data.frame(x,y,z)
d1

vector1 = d1$x # $ is used to extract var of col x 
vector1

vector2 = d1$X1
vector2

vector3 = d1$z
vector3

## PRACTICE QUESTIONS
# QUESTION 1
library(MASS)

?painters

library(MASS)
data=painters
data

str(data)

colour = data$Colour
colour
sch=data$School
sch

summary(painters)
summary(sch)

painters

typeof(sch)
typeof(colour)
class(colour)
class(data)

rownames(painters)
colnames(painters)

head(data)

#Extract data from a data frame
painters["Da Udine","Composition"]

#Attaching a data frame
#1. command attach()
attach(painters)
summary(sch)
summary(Drawing)

#Detaching 
detach(painters)
summary(sch)

#Subsets of a data frame
#subset()
subset(painters,Composition <= 6)
subset(painters, sch == 'F')
#Uninteresting columns can be deleted 
subset(painters,sch=="F",select=c(-3,-5))

