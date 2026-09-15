# Multivariate Normal Distribution and conditional Distribution

library(MASS)

mu <- c(10,20,30,40)

mu

Sigma <- matrix (c(
  9,3,2,1,
  3,16,4,2,
  2,4,25,5,
  1,2,5,36
),
nrow = 4,
byrow = TRUE)

Sigma

set.seed(123)

#multivariate random nor
sim_data <- mvrnorm( n = 100000, 
                     mu = mu,
                     Sigma = Sigma)
#convert to df
sim_data <- as.data.frame(sim_data)

#assign var names

names(sim_data) <- c("X1","X2","X3","X4")

head(sim_data)

# Check sample mean and covar matrix

colMeans(sim_data)

cov(sim_data)

# Partition the mean vector

#let: XA = X1 and XB = (X2,X3,X4)

mu_A <- mu[1]
mu_B <- mu[2:4]

mu_A
mu_B

#Sigma_AA

Sigma_AA <- matrix(
  Sigma[1,1],
  nrow = 1
)

Sigma_AB <- matrix(
  Sigma[1,2:4],
  nrow = 1
)

Sigma_BA <- matrix(
  Sigma[1,2:4],
  nrow=3
)

Sigma_BB <- Sigma[2:4,2:4]

Sigma_AA
Sigma_BB
Sigma_AB
Sigma_BA

#Specify values of conditioning variables

x_B <- c(22,32,41)
x_B

#Calc conditional mean

conditional_mean <- as.numeric(
  mu_A + Sigma_AB %*%
    solve(Sigma_BB)%*%
    (x_B - mu_B)
)

conditional_mean

# Calc conditional var

conditional_variance <- as.numeric(
  Sigma_AA - Sigma_AB %*% 
    solve(Sigma_BB) %*%
    Sigma_BA
)

conditional_variance

# Calc conditional standard deviation

conditional_sd <- sqrt(conditional_variance)
conditional_sd

#Display conditional distribution

# X1 | (X2 = 22, X3 = 32, X4 = 41 )

cat("Conditional Mean: ", conditional_mean,
    "\nConditional Var: ", conditional_variance,
    "\nConditional Standard Deviation: ", conditional_sd)

# Generate 1000 observations from conditional distribution

set.seed(123)

conditional_sample <- rnorm(
  n = 1000,
  mean = conditional_mean,
  sd = conditional_sd
)

#check sample mean and var
mean(conditional_sample)
var(conditional_sample)

# Compare theoretical and simulated results

#Conditional mean and var

conditional_mean
mean(conditional_sample)

conditional_variance
var(conditional_sample)

# Real Data: USArrests

data("USArrests")

head(USArrests)

# mean vector and covar

mu_us <- colMeans(USArrests)
mu_us

sigma_us <- cov(USArrests)
sigma_us

# Conditional distribution of murder given assault, urbanpop and rape

# let XA = murder XB = the other 3

#Mean vector

mu_a_us <- mu_us["Murder"]
mu_b_us <- mu_us[c("Assault","UrbanPop","Rape")]

mu_a_us
mu_b_us

#covar matrix blocks

sigma_aa_us <- matrix(
  sigma_us["Murder","Murder"],
  nrow = 1
  )

sigma_ab_us <- matrix(
  sigma_us["Murder",c("Assault","UrbanPop","Rape")],
  nrow = 1
)

sigma_ba_us <- matrix(
  sigma_us[c("Assault","UrbanPop","Rape"), "Murder"],
  nrow = 3
)

sigma_bb_us <- sigma_us[c("Assault","UrbanPop","Rape"),
                        c("Assault","UrbanPop","Rape")]

x_b_us <- c(Assault = 200,
            UrbanPop = 70,
            Rape= 75)
x_b_us

#conditional mean of murder

cond_mean_us <- as.numeric(
  mu_a_us + sigma_ab_us %*%
    solve(sigma_bb_us) %*%
    (x_b_us - mu_b_us)
)
cond_mean_us

#conditional var of murder

cond_var_us <- as.numeric(
  sigma_aa_us - sigma_ab_us %*%
    solve(sigma_bb_us) %*%
    sigma_ba_us
)
cond_var_us

#conditional standard deviation
cond_sd_us <- sqrt(cond_var_us)
cond_sd_us

#Display the final conditional distribution
cat("Conditional Mean: ", cond_mean_us,
    "\nConditional Var: ", cond_var_us,
    "\nConditional Standard Deviation: ", cond_sd_us)


# PRACTICE QUESTIONS

data("swiss")

head(swiss)

# Mean vector and covar matrix

colMeans(swiss)
cov(swiss)

mu_sw <- colMeans(swiss)
mu_sw

sigma_sw <- cov(swiss)
sigma_sw

#Question 2:  Conditional distribution of fertility

#mean vector
mu_a_sw <- mu_sw["Fertility"]
mu_b_sw <- mu_sw[c("Agriculture","Examination","Education")]
mu_a_sw
mu_b_sw


#conditional distribution given agri, exami, edu
sigma_aa_sw <- matrix(
  sigma_sw["Fertility","Fertility"],
  nrow = 1
)

sigma_ab_sw <- matrix(
  sigma_sw["Fertility",c("Agriculture","Examination","Education")],
  nrow = 1
)

sigma_ba_sw <- matrix(
  sigma_sw[c("Agriculture","Examination","Education"), "Fertility"],
  nrow = 3
)

sigma_bb_sw <- sigma_sw[c("Agriculture","Examination","Education"),
                        c("Agriculture","Examination","Education")]

x_b_sw <- c(Agriculture = 40,
            Examination = 20,
            Education= 12)
x_b_sw

# Conditional mean 
cond_mean_sw <- as.numeric(
  mu_a_sw + sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    (x_b_sw - mu_b_sw)
)
cond_mean_sw

#conditional var 

cond_var_sw <- as.numeric(
  sigma_aa_sw - sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    sigma_ba_sw
)
cond_var_sw

#conditional standard deviation
cond_sd_sw <- sqrt(cond_var_sw)
cond_sd_sw

#Display the final conditional distribution
cat("Conditional Mean: ", cond_mean_sw,
    "\nConditional Var: ", cond_var_sw,
    "\nConditional Standard Deviation: ", cond_sd_sw)

#Question 3: Conditional Distribution of Education

mu_a_sw <- mu_sw["Education"]
mu_b_sw <- mu_sw[c("Fertility","Examination","Catholic")]
mu_a_sw
mu_b_sw


sigma_aa_sw <- matrix(
  sigma_sw["Education","Education"],
  nrow = 1
)

sigma_ab_sw <- matrix(
  sigma_sw["Education",c("Fertility","Examination","Catholic")],
  nrow = 1
)

sigma_ba_sw <- matrix(
  sigma_sw[c("Fertility","Examination","Catholic"), "Education"],
  nrow = 3
)

sigma_bb_sw <- sigma_sw[c("Fertility","Examination","Catholic"),
                        c("Fertility","Examination","Catholic")]

x_b_sw <- c(Fertility = 80,
            Examination = 20,
            Catholic= 50)
x_b_sw

# Conditional mean 
cond_mean_sw <- as.numeric(
  mu_a_sw + sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    (x_b_sw - mu_b_sw)
)
cond_mean_sw

#conditional var

cond_var_sw <- as.numeric(
  sigma_aa_sw - sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    sigma_ba_sw
)
cond_var_sw

#conditional standard deviation
cond_sd_sw <- sqrt(cond_var_sw)
cond_sd_sw

#Display the final conditional distribution
cat("Conditional Mean: ", cond_mean_sw,
    "\nConditional Var: ", cond_var_sw,
    "\nConditional Standard Deviation: ", cond_sd_sw)

#Question 5: Own Example

# XA is Agriculture XB is Education +  Examination +Catholic
mu_a_sw <- mu_sw["Agriculture"]
mu_b_sw <- mu_sw[c("Education","Examination","Catholic")]
mu_a_sw
mu_b_sw


sigma_aa_sw <- matrix(
  sigma_sw["Agriculture","Agriculture"],
  nrow = 1
)
sigma_aa_sw
sigma_bb_sw
sigma_ab_sw <- matrix(
  sigma_sw["Agriculture",c("Education","Examination","Catholic")],
  nrow = 1
)

sigma_ba_sw <- matrix(
  sigma_sw[c("Education","Examination","Catholic"), "Agriculture"],
  nrow = 3
)

sigma_bb_sw <- sigma_sw[c("Education","Examination","Catholic"),
                        c("Education","Examination","Catholic")]

x_b_sw <- c(Education = 12,
            Examination = 20,
            Catholic= 70)
x_b_sw

# Conditional mean 
cond_mean_sw <- as.numeric(
  mu_a_sw + sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    (x_b_sw - mu_b_sw)
)
cond_mean_sw

#conditional var of murder

cond_var_sw <- as.numeric(
  sigma_aa_sw - sigma_ab_sw %*%
    solve(sigma_bb_sw) %*%
    sigma_ba_sw
)
cond_var_sw

#conditional standard deviation
cond_sd_sw <- sqrt(cond_var_sw)
cond_sd_sw

#Display the final conditional distribution
cat("Conditional Mean: ", cond_mean_sw,
    "\nConditional Var: ", cond_var_sw,
    "\nConditional Standard Deviation: ", cond_sd_sw)


# AIRQUALITY
data("airquality")

# Remove missing values
x <- na.omit(airquality)

# Mean vector and covariance matrix
mu_x <- colMeans(x)
sigma_x <- cov(x)

print(mu_x)
print(sigma_x)



# Mean vectors
mu_a_x <- mu_x["Ozone"]
mu_b_x <- mu_x[c("Solar", "Wind", "Temp")]

# Covariance components
sigma_aa_x <- matrix(
  sigma_x["Ozone", "Ozone"],
  nrow = 1
)

sigma_ab_x <- matrix(
  sigma_x["Ozone", c("Solar", "Wind", "Temp")],
  nrow = 1
)

sigma_ba_x <- matrix(
  sigma_x[c("Solar", "Wind", "Temp"), "Ozone"],
  nrow = 3
)

sigma_bb_x <- sigma_x[
  c("Solar", "Wind", "Temp"),
  c("Solar", "Wind", "Temp")
]

# Given values
x_b_x <- c(
  Solar = 200,
  Wind = 10,
  Temp = 80
)

# Conditional mean
cond_mean_x <- as.numeric(
  mu_a_x +
    sigma_ab_x %*%
    solve(sigma_bb_x) %*%
    (x_b_x - mu_b_x)
)

# Conditional variance
cond_var_x <- as.numeric(
  sigma_aa_x -
    sigma_ab_x %*%
    solve(sigma_bb_x) %*%
    sigma_ba_x
)

# Conditional standard deviation
cond_sd_x <- sqrt(cond_var_x)

# Final result
cat(
  "Conditional Mean:", cond_mean_x,
  "\nConditional Variance:", cond_var_x,
  "\nConditional Standard Deviation:", cond_sd_x
)
