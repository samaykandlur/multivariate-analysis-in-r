library (readxl)
wine <- read_excel("C:/Users/maths/Desktop/957015/MVA_Lab_Samay/Lab5/Wine.xlsx")
wine

head(wine)

#structure of data
str(wine)

dim(wine)

#Variable names
names(wine)

#convert class into a vector()
wine$Class <- as.factor(wine$Class)

#Factor levels
levels(wine$Class)

#Number of observations in each group
table(wine$Class)
colSums(is.na(wine))

#MANOVA

aggregate(
  cbind(Alcohol, Malic_Acid, Flavanoids) ~ Class, data = wine, FUN = mean
)

#Fit one way manova model
fit <- manova( cbind(Alcohol, Malic_Acid, Flavanoids) ~ Class, data = wine)

fit


summary(
  fit, test = "Wilks"
)

summary(
  fit, test = "Pillai"
)
summary(
  fit, test = "Roy"
)

# followup univar ANOVAs
summary.aov(fit)

#Extract individual anova tables
anova_results <- summary.aov(fit)
anova_results

#view group means
aggregate(
  cbind(Alcohol, Malic_Acid, Flavanoids) ~ Class, data = wine, FUN = mean
)


#boxplots of the response variables by class 

par(mfrow = c(1,3))

boxplot(
  Alcohol ~ Class,
  data = wine, 
  main = "Alcohol by Class",
  xlab = "Class",
  ylab = "Alcohol"
)

boxplot(
  Malic_Acid ~ Class,
  data = wine,
  main = "Malic Acid by Class",
  xlab = "Class",
  ylab = "Malic Acid"
)
boxplot(
  Malic_Acid ~ Class,
  data = wine,
  main = "Flavanoids Acid by Class",
  xlab = "Class",
  ylab = "Flavanoids"
)

par(mfrow = c(1,1))
#correlation among response variables
cor(
  wine[,c(
    "Alcohol",
    "Malic_Acid",
    "Flavanoids"
  )]
)

#Covar matrix of response variables
cov(
  wine[, c(
    "Alcohol",
    "Malic_Acid",
    "Flavanoids"
  )]
)

#Compare covariance matrices across the three groups 

cov(
  wine[wine$Class == 1,
       c("Alcohol", "Malic_Acid", "Flavanoids")]
)

cov(wine[wine$Class == 2,
         c("Alcohol","Malic_Acid", "Flavanoids")])
cov(wine[wine$Class == 3,
         c("Alcohol", "Malic_Acid", "Flavanoids")])

#followup pairwise comparisons

anova_malic <- aov(
  Alcohol ~ Class,
  data = wine)

summary(anova_malic)

TukeyHSD(anova_malic)

anova_flavanoids <- aov(
  Flavanoids ~ Class,
  data = wine
)

summary(
  fit,
  test = "Wilks"
)



#PRACTICE QUESTION

# Response variables:
# Ash
# Magnesium
# Total_Phenols

#MANOVA

# View group means

aggregate(
  cbind(Ash, Magnesium, Total_Phenols) ~ Class,
  data = wine,
  FUN = mean
)

# Fit one-way MANOVA model

fit <- manova(
  cbind(Ash, Magnesium, Total_Phenols) ~ Class,
  data = wine
)

fit

# Obtain Wilks' Lambda

summary(
  fit,
  test = "Wilks"
)

# Obtain Pillai's Trace

summary(
  fit,
  test = "Pillai"
)

# Obtain individual ANOVA results

summary.aov(fit)

# Extract individual ANOVA tables

anova_results <- summary.aov(fit)

anova_results


#COMPARE GROUP MEANS

# View group means

aggregate(
  cbind(Ash, Magnesium, Total_Phenols) ~ Class,
  data = wine,
  FUN = mean
)


#BOXPLOTS

# Boxplots of the response variables by Class

par(mfrow = c(1,3))

boxplot(
  Ash ~ Class,
  data = wine,
  main = "Ash by Class",
  xlab = "Class",
  ylab = "Ash"
)

boxplot(
  Magnesium ~ Class,
  data = wine,
  main = "Magnesium by Class",
  xlab = "Class",
  ylab = "Magnesium"
)

boxplot(
  Total_Phenols ~ Class,
  data = wine,
  main = "Total Phenols by Class",
  xlab = "Class",
  ylab = "Total Phenols"
)

par(mfrow = c(1,1))

#CORRELATION AMONG RESPONSE VARIABLES

cor(
  wine[, c(
    "Ash",
    "Magnesium",
    "Total_Phenols"
  )]
)


#COVARIANCE MATRIX

cov(
  wine[, c(
    "Ash",
    "Magnesium",
    "Total_Phenols"
  )]
)


#COVARIANCE MATRICES ACROSS THE THREE GROUPS


# Class 1

cov(
  wine[
    wine$Class == 1,
    c("Ash", "Magnesium", "Total_Phenols")
  ]
)

# Class 2

cov(
  wine[
    wine$Class == 2,
    c("Ash", "Magnesium", "Total_Phenols")
  ]
)

# Class 3

cov(
  wine[
    wine$Class == 3,
    c("Ash", "Magnesium", "Total_Phenols")
  ]
)


#FOLLOW-UP PAIRWISE COMPARISONS


# ANOVA for Ash

anova_ash <- aov(
  Ash ~ Class,
  data = wine
)

summary(anova_ash)

TukeyHSD(anova_ash)

# ANOVA for Magnesium

anova_magnesium <- aov(
  Magnesium ~ Class,
  data = wine
)

summary(anova_magnesium)

TukeyHSD(anova_magnesium)

# ANOVA for Total Phenols

anova_total_phenols <- aov(
  Total_Phenols ~ Class,
  data = wine
)

summary(anova_total_phenols)

TukeyHSD(anova_total_phenols)


#MANOVA RESULTS


# Wilks' Lambda

summary(
  fit,
  test = "Wilks"
)

# Pillai's Trace

summary(
  fit,
  test = "Pillai"
)

