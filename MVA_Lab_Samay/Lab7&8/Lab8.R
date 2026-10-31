#Factor analysis

data("mtcars")

data_fa <- mtcars[,c("mpg", "disp", "drat", "wt","qsec")]

data_scaled <- scale(data_fa)

cor_matrix <- cor(data_scaled)

print("Corr matrix: ")
print(cor_matrix)

eigen_values <- eigen(cor_matrix)$values
print("Eigen Values:")
print(eigen_values)

plot(eigen_values,
     type = "b",
     main = "Scree Plot",
     xlab = "Factor Number",
     ylab = "Eigenvalue")

fa_result <- factanal(data_scaled, factors = 2, rotation = "varimax")
print(fa_result)

loading_matrix <- as.matrix(fa_result$loadings)

communialities <- rowSums(loadings_matrix^2)

specific_variance <- fa_result$uniquenesses

fa_table <- cbind(loadings_matrix,
                  Communality = communialities,
                  Specific_Variance = specific_variance)

print("Final Factor Analysis Table:")
print(round(fa_table, 3))


#Practice Questions

#q1 

# 1. Load dataset
data(USArrests)

USArrests_data <- USArrests
View(USArrests_data)

# 2. Select variables
data_fa <- USArrests_data[, c("Murder", "Assault", "UrbanPop", "Rape")]

# 3. Standardize data
data_scaled <- scale(data_fa)

# 4. Correlation matrix
cor_matrix <- cor(data_scaled)
print("Correlation Matrix:")
print(cor_matrix)

# 5. Eigenvalues
eigen_values <- eigen(cor_matrix)$values
print("Eigenvalues:")
print(eigen_values)

# 6. Scree Plot
plot(eigen_values,
     type = "b",
     main = "Scree Plot",
     xlab = "Factor Number",
     ylab = "Eigenvalue")

# 7. Perform Factor Analysis
fa_result <- factanal(data_scaled, factors = 4, rotation = "varimax")
print(fa_result)

# 8. Extract factor loadings
loadings_matrix <- as.matrix(fa_result$loadings)

# 9. Compute communalities
communalities <- rowSums(loadings_matrix^2)

# 10. Extract specific variance (uniqueness)
specific_variance <- fa_result$uniquenesses

# 11. Create final factor analysis table
fa_table <- cbind(loadings_matrix,
                  Communality = communalities,
                  Specific_Variance = specific_variance)

print("Final Factor Analysis Table:")
print(round(fa_table, 3))

#q2 

# Install once if required
install.packages("readxl")

# Load library
library(readxl)

# Load Excel dataset
big_five_personality_teaching_dataset <-
  read_excel("C:/Users/maths/Desktop/957015/MVA_Lab_Samay/Lab7&8/big_five_personality_teaching_dataset.xlsx")

# Convert to data frame
big_five_personality_teaching_dataset <-
  as.data.frame(big_five_personality_teaching_dataset)

# View dataset
View(big_five_personality_teaching_dataset)

# Select numerical variables
data_fa <- big_five_personality_teaching_dataset[
  , sapply(big_five_personality_teaching_dataset, is.numeric),
  drop = FALSE
]

# Remove missing rows
data_fa <- na.omit(data_fa)

# Continue with Factor Analysis
data_scaled <- scale(data_fa)

cor_matrix <- cor(data_scaled)
print(cor_matrix)

eigen_values <- eigen(cor_matrix)$values
print(eigen_values)

plot(eigen_values,
     type = "b",
     main = "Scree Plot",
     xlab = "Factor Number",
     ylab = "Eigenvalue")

fa_result <- factanal(data_scaled, factors = 6, rotation = "varimax")
print(fa_result)

loadings_matrix <- as.matrix(fa_result$loadings)

communalities <- rowSums(loadings_matrix^2)
specific_variance <- fa_result$uniquenesses

fa_table <- cbind(
  loadings_matrix,
  Communality = communalities,
  Specific_Variance = specific_variance
)

print(round(fa_table, 3))

