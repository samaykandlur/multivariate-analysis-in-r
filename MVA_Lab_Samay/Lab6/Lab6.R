
if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl")
}

library(readxl)


energy <- read_excel(
  "C:/Users/maths/Desktop/samay/Energy_Efficiency_Multivariate_Regression_data.xlsx"
)

energy <- as.data.frame(energy)


head(energy)


str(energy)

dim(energy)

names(energy)

summary(energy)

colSums(is.na(energy))

required_variables <- c(
  "Y1_Heating_Load",
  "Y2_Cooling_Load",
  "X1_Relative_Compactness",
  "X2_Surface_Area",
  "X3_Wall_Area",
  "X4_Roof_Area",
  "X5_Overall_Height",
  "X6_Orientation",
  "X7_Glazing_Area"
)

missing_variables <- setdiff(
  required_variables,
  names(energy)
)

if (length(missing_variables) > 0) {
  stop(
    paste(
      "Missing variables:",
      paste(missing_variables, collapse = ", ")
    )
  )
}

energy <- energy[
  complete.cases(energy[, required_variables]),
]

energy$X6_Orientation <- as.factor(energy$X6_Orientation)

levels(energy$X6_Orientation)

table(energy$X6_Orientation)



summary(energy$Y1_Heating_Load)

summary(energy$Y2_Cooling_Load)

mean(energy$Y1_Heating_Load)

mean(energy$Y2_Cooling_Load)

sd(energy$Y1_Heating_Load)

sd(energy$Y2_Cooling_Load)


cor(
  energy$Y1_Heating_Load,
  energy$Y2_Cooling_Load
)

plot(
  energy$Y1_Heating_Load,
  energy$Y2_Cooling_Load,
  main = "Heating Load versus Cooling Load",
  xlab = "Heating Load",
  ylab = "Cooling Load",
  pch = 19
)

model <- lm(
  cbind(Y1_Heating_Load, Y2_Cooling_Load) ~
    X1_Relative_Compactness +
    X2_Surface_Area +
    X3_Wall_Area +
    X4_Roof_Area +
    X5_Overall_Height +
    X6_Orientation +
    X7_Glazing_Area,
  data = energy
)


summary(model)

summary.aov(model)


coefficients <- coef(model)

print(coefficients)

print_equation <- function(coef_values, response_name) {
  
  coef_values <- round(coef_values, 4)
  
  intercept <- coef_values[1]
  
  if (is.na(intercept) || !is.finite(intercept)) {
    cat(
      "The intercept for",
      response_name,
      "cannot be estimated.\n"
    )
    return(invisible(NULL))
  }
  
  predictor_coefs <- coef_values[-1]
  predictor_names <- names(predictor_coefs)
  
  equation <- paste0(response_name, " = ", intercept)
  
  for (i in seq_along(predictor_coefs)) {
    
    b <- predictor_coefs[i]
    predictor <- predictor_names[i]
    
    if (is.na(b) || !is.finite(b)) {
      next
    }
    
    if (b >= 0) {
      equation <- paste0(
        equation, " + ", abs(b), " * ", predictor
      )
    } else {
      equation <- paste0(
        equation, " - ", abs(b), " * ", predictor
      )
    }
  }
  
  cat(equation, "\n\n")
}

print_equation(
  coefficients[, "Y1_Heating_Load"],
  "Fitted Heating Load"
)

print_equation(
  coefficients[, "Y2_Cooling_Load"],
  "Fitted Cooling Load"
)


summary(model)


fitted_values <- fitted(model)
head(fitted_values)
fitted_heating <- fitted_values[, 1]
fitted_cooling <- fitted_values[, 2]


residual_values <- residuals(model)

head(residual_values)
residual_heating <- residual_values[, 1]

residual_cooling <- residual_values[, 2]


heating_results <- data.frame(
  Observed_Heating = energy$Y1_Heating_Load,
  Fitted_Heating = fitted_heating,
  Residual_Heating = residual_heating
)

head(heating_results)




cooling_results <- data.frame(
  Observed_Cooling = energy$Y2_Cooling_Load,
  Fitted_Cooling = fitted_cooling,
  Residual_Cooling = residual_cooling
)

head(cooling_results)

plot(
  energy$Y1_Heating_Load,
  fitted_heating,
  main = "Observed versus Fitted Heating Load",
  xlab = "Observed Heating Load",
  ylab = "Fitted Heating Load",
  pch = 19
)

abline(a = 0, b = 1, col = "red", lwd = 2)

plot(
  energy$Y2_Cooling_Load,
  fitted_cooling,
  main = "Observed versus Fitted Cooling Load",
  xlab = "Observed Cooling Load",
  ylab = "Fitted Cooling Load",
  pch = 19
)

abline(a = 0, b = 1, col = "red", lwd = 2)


plot(
  fitted_heating,
  residual_heating,
  main = "Residuals versus Fitted Heating Load",
  xlab = "Fitted Heating Load",
  ylab = "Residuals",
  pch = 19
)

abline(h = 0, col = "red", lwd = 2)

plot(
  fitted_cooling,
  residual_cooling,
  main = "Residuals versus Fitted Cooling Load",
  xlab = "Fitted Cooling Load",
  ylab = "Residuals",
  pch = 19
)

abline(h = 0, col = "red", lwd = 2)


hist(
  residual_heating,
  main = "Histogram of Heating Load Residuals",
  xlab = "Residuals",
  col = "lightblue"
)

hist(
  residual_cooling,
  main = "Histogram of Cooling Load Residuals",
  xlab = "Residuals",
  col = "lightgreen"
)



MSE_heating <- mean(residual_heating^2)

MSE_cooling <- mean(residual_cooling^2)

cat("MSE for Heating Load =", MSE_heating, "\n")

cat("MSE for Cooling Load =", MSE_cooling, "\n")


R2_heating <- 1 -
  sum(residual_heating^2) /
  sum(
    (energy$Y1_Heating_Load -
       mean(energy$Y1_Heating_Load))^2
  )

R2_cooling <- 1 -
  sum(residual_cooling^2) /
  sum(
    (energy$Y2_Cooling_Load -
       mean(energy$Y2_Cooling_Load))^2
  )

cat("R-squared for Heating Load =", R2_heating, "\n")

cat("R-squared for Cooling Load =", R2_cooling, "\n")


results <- data.frame(
  Observed_Heating = energy$Y1_Heating_Load,
  Fitted_Heating = fitted_heating,
  Residual_Heating = residual_heating,
  Observed_Cooling = energy$Y2_Cooling_Load,
  Fitted_Cooling = fitted_cooling,
  Residual_Cooling = residual_cooling
)

head(results)


practice_model <- lm(
  cbind(Y1_Heating_Load, Y2_Cooling_Load) ~
    X3_Wall_Area +
    X4_Roof_Area +
    X7_Glazing_Area,
  data = energy
)

summary(practice_model)

summary.aov(practice_model)
