# ============================================
# FILE 16: REPORT FOLDER INVENTORY
# ============================================

report_dir <- file.path(getwd(), "06_Report")

dir.create(
  report_dir,
  showWarnings = FALSE,
  recursive = TRUE
)

report_files <- list.files(
  report_dir,
  recursive = TRUE,
  full.names = TRUE
)

print(basename(report_files))

cat(
  "\nExisting report files:",
  length(report_files),
  "\n"
)
# ============================================
# FILE 16: STEP 2
# CORRECT MULTICOLLINEARITY CHECK
# ============================================

# Check whether car package is installed

if (requireNamespace("car", quietly = TRUE)) {
  
  vif_results <- car::vif(adjusted_model)
  
  print(vif_results)
  
} else {
  
  install.packages("car")
  
  library(car)
  
  vif_results <- car::vif(adjusted_model)
  
  print(vif_results)
  
}

# ============================================
# FILE 16: STEP 3
# CHECK LINEARITY OF THE LOGIT
# ============================================

# Create a model with a quadratic term

adjusted_model_quadratic <- update(
  adjusted_model,
  . ~ . + I(contacts_total^2)
)

# Compare the two models

linearity_test <- anova(
  adjusted_model,
  adjusted_model_quadratic,
  test = "Chisq"
)

print(linearity_test)

# ============================================
# FILE 16: STEP 4
# QUADRATIC LOGISTIC REGRESSION MODEL
# ============================================

library(dplyr)

# 1. CENTER CONTACTS TOTAL

analysis_data <- analysis_data %>%
  mutate(
    contacts_centered =
      contacts_total - mean(contacts_total, na.rm = TRUE),
    
    contacts_centered_sq =
      contacts_centered^2
  )


# 2. FIT LINEAR MODEL

model_linear_final <- glm(
  pneumonia ~
    participant_sex +
    participant_age_group_sample +
    contacts_centered,
  
  data = analysis_data,
  family = binomial
)


# 3. FIT QUADRATIC MODEL

model_quadratic_final <- glm(
  pneumonia ~
    participant_sex +
    participant_age_group_sample +
    contacts_centered +
    contacts_centered_sq,
  
  data = analysis_data,
  family = binomial
)


# 4. COMPARE MODELS

model_comparison <- anova(
  model_linear_final,
  model_quadratic_final,
  test = "Chisq"
)

print(model_comparison)


# 5. COMPARE AIC

cat("\nLINEAR MODEL AIC:\n")
print(AIC(model_linear_final))

cat("\nQUADRATIC MODEL AIC:\n")
print(AIC(model_quadratic_final))


# 6. QUADRATIC MODEL SUMMARY

summary(model_quadratic_final)


# 7. ODDS RATIOS AND 95% CI

coefficients <- coef(model_quadratic_final)

confidence_intervals <- confint.default(
  model_quadratic_final
)

quadratic_or_table <- data.frame(
  Predictor = names(coefficients),
  
  OR = exp(coefficients),
  
  Lower_95_CI = exp(confidence_intervals[, 1]),
  
  Upper_95_CI = exp(confidence_intervals[, 2]),
  
  P_value = summary(model_quadratic_final)$coefficients[, 4]
)

quadratic_or_table <- quadratic_or_table %>%
  mutate(
    OR = round(OR, 3),
    Lower_95_CI = round(Lower_95_CI, 3),
    Upper_95_CI = round(Upper_95_CI, 3),
    P_value = round(P_value, 4)
  )

print(quadratic_or_table)


# 8. CHECK MODEL CONVERGENCE

cat(
  "\nModel converged:",
  model_quadratic_final$converged,
  "\n"
)

cat(
  "\nObservations:",
  nobs(model_quadratic_final),
  "\n"
)


# 9. SAVE MODEL

saveRDS(
  model_quadratic_final,
  "03_Clean_Data/16_01_Quadratic_Logistic_Model.RDS"
)


# 10. SAVE RESULTS TABLE

write.csv(
  quadratic_or_table,
  "04_Results_Tables/16_01_Quadratic_Model_OR.csv",
  row.names = FALSE
)

cat("\nQuadratic model and results table saved successfully.\n")



# ============================================
# FILE 16: STEP 5
# CALCULATE QUADRATIC TURNING POINT
# ============================================

# Calculate mean contacts

mean_contacts <- mean(
  analysis_data$contacts_total,
  na.rm = TRUE
)

# Extract coefficients

b1 <- coef(model_quadratic_final)["contacts_centered"]

b2 <- coef(model_quadratic_final)["contacts_centered_sq"]

# Calculate turning point

turning_point_centered <- -b1 / (2 * b2)

turning_point_actual <- mean_contacts +
  turning_point_centered

cat("Mean contacts:", mean_contacts, "\n")

cat(
  "Estimated turning point:",
  turning_point_actual,
  "\n"
)

cat(
  "Model converged:",
  model_quadratic_final$converged,
  "\n"
)