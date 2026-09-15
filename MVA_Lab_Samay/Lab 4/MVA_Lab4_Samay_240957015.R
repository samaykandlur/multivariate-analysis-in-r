install.packages("Hotelling")
library(Hotelling)
data(iris)

head(iris)

#Select two species
setosa <- subset(iris, Species == "setosa")[,1:4]
setosa

versicolor <- subset(iris, Species == "versicolor")[,1:4]
versicolor

#Sample sizes
cat("\nSample size of setosa: ", nrow(setosa),"\n")
cat("\nSample size of setosa: ", nrow(versicolor),"\n")


#Mean vectors 
cat("\n Mean vector of setosa: \n")
print(colMeans(setosa))

cat("\n Mean vector of versicolor: \n")
print(colMeans(versicolor))

#Covariance Matrices 
cat("\nCovar matrix of setosa\n")
print(cov(setosa))

cat("\nCov matrix of versicolor\n")
print(cov(versicolor))

# State the hypothesis 

cat("\nNull Hypothesis (H0):\n")
cat("The population mean vectors of setosa and versicolor are equal.\n")
cat("Alternate Hypothesis (H1):\n")
cat("The population mean vectors of setosa and versicolor are different\n")

result <- hotelling.test(setosa,versicolor)

# Display test result 
cat("\nHotellings Two Sample T^2 Test Result:")
print(result)

# Extract and Display p-value 

pvalue <- result$pval
cat("\nP-value = ", format(pval, scientific = TRUE), "\n")

# P-value is probability value,  if its >0.5 accept the null hypothesis
# Numerator degree of freedom: eg: p = 4 for the 4 cols petal size, sepal size..
# Denominator degree of freedom: n1 + n2 -p -1 | n1 and n2 are sample sizes


# Decision Rule

alpha <- 0.05

if(pvalue < alpha){
  cat("\nDecision: Reject the Null Hypothesis H(0)\n")
  cat("\nConclusion\n")
  cat("There is sufficient statistical evidence at the 5% significance level\n")
  cat("to conclude that the population mean vectors of setosa\n")
  cat("and versicolor are significantly different.\n)")
  } else {
  cat("\nDecision: Fail to reject the Null Hypothesis H(0)\n")
  cat("There is insufficient statistical evidence at 5% significance level\n")
  cat("to conclude that the population mean vectors of setosa and\n")
  cat("versicolor are significantly different.\n")
}

# Practice Question 
# Using mtcars dataset, perform hotellings two sample t^2 test to compare
# Automatic and manual transmission cars based on: 
# MPG, HP, and Wt

data(mtcars)
head(mtcars)

# Select MPG, HP, and Wt and group into automatic and manual
auto <- subset(mtcars, am == 0, select = c("mpg", "hp", "wt"))
head(auto)

man <- subset(mtcars, am == 1, select = c("mpg", "hp", "wt"))
head(man)

# Sample Sizes
cat("\nSample size of automatic: ", nrow(auto))
cat("\nSample size of manual: ", nrow(man))

# Mean vectors
cat("\nMean vector of automatic: ")
print(colMeans(auto))
cat("\nMean vector of manual: ")
print(colMeans(man))

# Covar Matrices
cat("\nCovar Matrix of automatic: \n")
print(cov(auto))
cat("\nCovar Matrix of manual:\n")
print(cov(man))

# State the hypothesis

cat("\nNull Hypothesis (H0):\n")
cat("The population mean vectors of automatic and manual cars are equal.\n")
cat("\nAlternate Hypothesis (H1):\n")
cat("The population mean vectors of automatic and manual cars are different.\n")

result <- hotelling.test(auto,man)

cat("\nHotellings Two Sample T^2 Test Result:")
print(result)

alpha = 0.05

pvalue <- result$pval
cat("P-value: ", format(pvalue, scientific = TRUE))

if(pvalue < alpha){
  cat("\nDecision: Reject the Null Hypothesis H(0)\n")
  cat("\nConclusion\n")
  cat("There is sufficient statistical evidence at the 5% significance level\n")
  cat("to conclude that the mean vectors of automatic\n")
  cat("and manual cars are significantly different.\n)")
} else {
  cat("\nDecision: Fail to reject the Null Hypothesis H(0)\n")
  cat("There is insufficient statistical evidence at 5% significance level\n")
  cat("to conclude that the mean vectors of automatic and\n")
  cat("manual cars are significantly different.\n")
}

