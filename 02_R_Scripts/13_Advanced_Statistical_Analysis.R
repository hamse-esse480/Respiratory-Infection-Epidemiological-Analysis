
# ============================================================
# FILE 13: ADVANCED STATISTICAL ANALYSIS
# PROJECT: DIGAALE IDP CAMP, SOMALILAND
# OUTCOME: RECORDED PNEUMONIA STATUS
# ============================================================

library(dplyr)

# ============================================================
# STEP 1: SET DIRECTORIES AND SAVE FUNCTION
# ============================================================

results_dir <- "04_Results_Tables"
clean_dir <- "03_Clean_Data"

save_if_new <- function(data, filename) {
  
  file_path <- file.path(results_dir, filename)
  
  if (!file.exists(file_path)) {
    write.csv(data, file_path, row.names = FALSE)
    message("Saved: ", filename)
  } else {
    message("Existing file preserved: ", filename)
  }
}

# ============================================================
# STEP 2: LOAD CLEANED DATASETS
# ============================================================

participant_data_clean <- readRDS(
  file.path(clean_dir, "participant_data_clean.RDS")
)

contact_data_contactors_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactors_clean.RDS")
)

contact_data_contactees_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactees_clean.RDS")
)

# ============================================================
# STEP 3: REBUILD CONTACTEE SUMMARY
# CORRECT CATEGORY CAPITALIZATION
# ============================================================

contactee_summary <- contact_data_contactees_clean %>%
  group_by(contactor_id) %>%
  summarise(
    
    total_contactees = n(),
    
    physical_contacts = sum(
      contact_type == "Physical",
      na.rm = TRUE
    ),
    
    nonphysical_contacts = sum(
      contact_type == "Nonphysical",
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

# Verify contact type totals

print(
  contactee_summary %>%
    summarise(
      Total_Contactees = sum(total_contactees),
      Physical = sum(physical_contacts),
      Nonphysical = sum(nonphysical_contacts)
    )
)

# ============================================================
# STEP 4: PREPARE INTEGRATED PARTICIPANT DATA
# ============================================================

contactor_selected <- contact_data_contactors_clean %>%
  select(
    id,
    contacts_total,
    contacts_other_est
  ) %>%
  rename(contactor_id = id)

analysis_data <- participant_data_clean %>%
  left_join(
    contactor_selected,
    by = "contactor_id"
  ) %>%
  left_join(
    contactee_summary,
    by = "contactor_id"
  )

# Convert outcome to Yes / No

analysis_data <- analysis_data %>%
  mutate(
    pneumonia_status = case_when(
      pneumonia == TRUE ~ "Yes",
      pneumonia == FALSE ~ "No",
      TRUE ~ NA_character_
    ),
    pneumonia_status = factor(
      pneumonia_status,
      levels = c("No", "Yes")
    )
  )

# Check outcome

print(table(
  analysis_data$pneumonia_status,
  useNA = "ifany"
))

# ============================================================
# STEP 5: DESCRIPTIVE OUTCOME SUMMARY
# ============================================================

pneumonia_summary <- analysis_data %>%
  filter(!is.na(pneumonia_status)) %>%
  count(pneumonia_status, name = "Frequency") %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(pneumonia_summary)

save_if_new(
  pneumonia_summary,
  "13_01_Pneumonia_Outcome_Summary.csv"
)

# ============================================================
# STEP 6: BIVARIATE ANALYSIS
# CATEGORICAL VARIABLES
# ============================================================

categorical_variables <- c(
  "participant_sex",
  "participant_age_group_sample",
  "occupation",
  "travel_0_5km",
  "travel_5_10km",
  "travel_10_50km",
  "travel_50km_gt"
)

categorical_results <- list()

for (variable in categorical_variables) {
  
  temp_data <- analysis_data %>%
    select(
      pneumonia_status,
      all_of(variable)
    ) %>%
    filter(
      !is.na(pneumonia_status),
      !is.na(.data[[variable]])
    )
  
  temp_data[[variable]] <- droplevels(
    as.factor(temp_data[[variable]])
  )
  
  tab <- table(
    temp_data[[variable]],
    temp_data$pneumonia_status
  )
  
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    next
  }
  
  chi_result <- suppressWarnings(
    chisq.test(tab, correct = FALSE)
  )
  
  expected <- chi_result$expected
  
  # Select appropriate p-value method
  
  if (any(expected < 5) && all(dim(tab) == c(2, 2))) {
    
    test_result <- fisher.test(tab)
    test_method <- "Fisher exact test"
    
  } else if (any(expected < 5)) {
    
    test_result <- chisq.test(
      tab,
      simulate.p.value = TRUE,
      B = 10000
    )
    
    test_method <- "Chi-square with simulated p-value"
    
  } else {
    
    test_result <- chi_result
    test_method <- "Pearson Chi-square"
    
  }
  
  # Cramer's V
  
  n_total <- sum(tab)
  
  cramers_v <- sqrt(
    as.numeric(chi_result$statistic) /
      (
        n_total *
          min(nrow(tab) - 1, ncol(tab) - 1)
      )
  )
  
  categorical_results[[variable]] <- data.frame(
    Variable = variable,
    Sample_Size = n_total,
    Test = test_method,
    Chi_Square = round(
      as.numeric(chi_result$statistic), 3
    ),
    Degrees_of_Freedom = as.numeric(
      chi_result$parameter
    ),
    P_Value = test_result$p.value,
    Cramers_V = round(cramers_v, 3),
    Minimum_Expected = round(min(expected), 2)
  )
  
  cat("\n====================================\n")
  cat("VARIABLE:", variable, "\n")
  print(tab)
  print(test_result)
  cat("Cramer's V:", round(cramers_v, 3), "\n")
}

categorical_results_table <- bind_rows(
  categorical_results
)

print(categorical_results_table)

save_if_new(
  categorical_results_table,
  "13_02_Categorical_Bivariate_Analysis.csv"
)

# ============================================================
# STEP 7: BIVARIATE ANALYSIS
# CONTINUOUS VARIABLES
# ============================================================

continuous_variables <- c(
  "household_size",
  "contacts_total"
)

continuous_results <- list()

for (variable in continuous_variables) {
  
  temp_data <- analysis_data %>%
    select(
      pneumonia_status,
      all_of(variable)
    ) %>%
    filter(
      !is.na(pneumonia_status),
      !is.na(.data[[variable]])
    )
  
  temp_data[[variable]] <- as.numeric(
    temp_data[[variable]]
  )
  
  group_summary <- temp_data %>%
    group_by(pneumonia_status) %>%
    summarise(
      N = n(),
      Median = median(.data[[variable]]),
      Q1 = quantile(.data[[variable]], 0.25),
      Q3 = quantile(.data[[variable]], 0.75),
      .groups = "drop"
    )
  
  wilcox_result <- wilcox.test(
    temp_data[[variable]] ~
      temp_data$pneumonia_status,
    exact = FALSE
  )
  
  continuous_results[[variable]] <- data.frame(
    Variable = variable,
    N = nrow(temp_data),
    Median_No = group_summary$Median[
      group_summary$pneumonia_status == "No"
    ],
    Median_Yes = group_summary$Median[
      group_summary$pneumonia_status == "Yes"
    ],
    P_Value = wilcox_result$p.value
  )
  
  cat("\nVARIABLE:", variable, "\n")
  print(group_summary)
  print(wilcox_result)
}

continuous_results_table <- bind_rows(
  continuous_results
)

print(continuous_results_table)

save_if_new(
  continuous_results_table,
  "13_03_Continuous_Bivariate_Analysis.csv"
)

# ============================================================
# STEP 8: BINARY LOGISTIC REGRESSION
# ============================================================

# Prepare complete-case model dataset

model_data <- analysis_data %>%
  select(
    pneumonia_status,
    participant_sex,
    participant_age_group_sample,
    household_size,
    contacts_total
  ) %>%
  filter(
    complete.cases(.)
  ) %>%
  mutate(
    pneumonia_binary = ifelse(
      pneumonia_status == "Yes", 1, 0
    ),
    participant_sex = droplevels(
      as.factor(participant_sex)
    ),
    participant_age_group_sample = droplevels(
      as.factor(participant_age_group_sample)
    ),
    household_size = as.numeric(household_size),
    contacts_total = as.numeric(contacts_total)
  )

# Set reference categories

if ("female" %in% levels(model_data$participant_sex)) {
  model_data$participant_sex <- relevel(
    model_data$participant_sex,
    ref = "female"
  )
}

if ("15-29" %in% levels(
  model_data$participant_age_group_sample
)) {
  model_data$participant_age_group_sample <- relevel(
    model_data$participant_age_group_sample,
    ref = "15-29"
  )
}

# Check model sample

cat("\nMODEL SAMPLE SIZE:", nrow(model_data), "\n")

cat(
  "Pneumonia cases:",
  sum(model_data$pneumonia_binary == 1),
  "\n"
)

cat(
  "Non-cases:",
  sum(model_data$pneumonia_binary == 0),
  "\n"
)

# Fit logistic regression

logistic_model <- glm(
  pneumonia_binary ~
    participant_sex +
    participant_age_group_sample +
    household_size +
    contacts_total,
  data = model_data,
  family = binomial(link = "logit")
)

print(summary(logistic_model))

# ============================================================
# STEP 9: CALCULATE CRUDE AND ADJUSTED ODDS RATIOS
# ============================================================

model_coefficients <- summary(
  logistic_model
)$coefficients

model_or <- exp(
  coef(logistic_model)
)

model_ci <- exp(
  confint.default(logistic_model)
)

logistic_results <- data.frame(
  Variable = names(model_or),
  Odds_Ratio = round(model_or, 3),
  Lower_95_CI = round(model_ci[, 1], 3),
  Upper_95_CI = round(model_ci[, 2], 3),
  P_Value = round(
    model_coefficients[, 4], 4
  )
)

print(logistic_results)

save_if_new(
  logistic_results,
  "13_04_Adjusted_Logistic_Regression.csv"
)

# ============================================================
# STEP 10: MODEL INFORMATION
# ============================================================

model_information <- data.frame(
  Indicator = c(
    "Total participants in model",
    "Recorded pneumonia cases",
    "Participants without recorded pneumonia",
    "Number of model coefficients",
    "AIC",
    "Null deviance",
    "Residual deviance"
  ),
  Value = c(
    nrow(model_data),
    sum(model_data$pneumonia_binary == 1),
    sum(model_data$pneumonia_binary == 0),
    length(coef(logistic_model)),
    AIC(logistic_model),
    logistic_model$null.deviance,
    logistic_model$deviance
  )
)

print(model_information)

save_if_new(
  model_information,
  "13_05_Logistic_Model_Information.csv"
)

# Save model object without overwriting an old one

model_file <- file.path(
  clean_dir,
  "pneumonia_logistic_model.RDS"
)

if (!file.exists(model_file)) {
  saveRDS(logistic_model, model_file)
  message("Logistic model saved.")
} else {
  message("Existing logistic model preserved.")
}

# ============================================================
# STEP 11: FINAL ANALYSIS SUMMARY
# ============================================================

final_analysis_summary <- data.frame(
  Analysis = c(
    "Categorical bivariate analysis",
    "Continuous bivariate analysis",
    "Binary logistic regression"
  ),
  Variables_Analyzed = c(
    nrow(categorical_results_table),
    nrow(continuous_results_table),
    length(coef(logistic_model)) - 1
  )
)

print(final_analysis_summary)

save_if_new(
  final_analysis_summary,
  "13_06_Advanced_Analysis_Summary.csv"
)

# ============================================================
# END OF FILE 13
# ============================================================

message(
  "FILE 13: ADVANCED STATISTICAL ANALYSIS COMPLETED."
)




# ============================================================
# FILE 13: CORRECTION
# CRUDE AND ADJUSTED ODDS RATIOS
# ============================================================

library(dplyr)

# STEP 1: PREPARE ANALYSIS DATA

model_data_corrected <- analysis_data %>%
  select(
    pneumonia_status,
    participant_sex,
    participant_age_group_sample,
    contacts_total
  ) %>%
  filter(complete.cases(.)) %>%
  mutate(
    pneumonia_binary = ifelse(
      pneumonia_status == "Yes", 1, 0
    ),
    participant_sex = droplevels(
      factor(participant_sex)
    ),
    participant_age_group_sample = droplevels(
      factor(participant_age_group_sample)
    ),
    contacts_total = as.numeric(contacts_total)
  )

# Set reference categories

model_data_corrected$participant_sex <- relevel(
  model_data_corrected$participant_sex,
  ref = "female"
)

model_data_corrected$participant_age_group_sample <- relevel(
  model_data_corrected$participant_age_group_sample,
  ref = "15-29"
)

# Check model sample

cat("Total participants:", nrow(model_data_corrected), "\n")
cat("Pneumonia cases:",
    sum(model_data_corrected$pneumonia_binary == 1), "\n")

# STEP 2: CRUDE LOGISTIC REGRESSION

crude_model <- glm(
  pneumonia_binary ~
    participant_sex +
    participant_age_group_sample +
    contacts_total,
  data = model_data_corrected,
  family = binomial(link = "logit")
)

print(summary(crude_model))

# STEP 3: ADJUSTED LOGISTIC REGRESSION

adjusted_model <- glm(
  pneumonia_binary ~
    participant_sex +
    participant_age_group_sample +
    contacts_total,
  data = model_data_corrected,
  family = binomial(link = "logit")
)

print(summary(adjusted_model))

# STEP 4: EXTRACT OR, 95% CI AND P-VALUE

extract_or <- function(model, model_type) {
  
  coefficients <- summary(model)$coefficients
  
  odds_ratio <- exp(coef(model))
  
  confidence_interval <- exp(
    confint.default(model)
  )
  
  data.frame(
    Model = model_type,
    Variable = names(odds_ratio),
    OR = round(odds_ratio, 3),
    Lower_95_CI = round(
      confidence_interval[, 1], 3
    ),
    Upper_95_CI = round(
      confidence_interval[, 2], 3
    ),
    P_Value = round(
      coefficients[, 4], 4
    )
  )
}

crude_results <- extract_or(
  crude_model,
  "Crude OR"
)

adjusted_results <- extract_or(
  adjusted_model,
  "Adjusted OR"
)

# STEP 5: COMBINE RESULTS

combined_or_results <- bind_rows(
  crude_results,
  adjusted_results
)

print(combined_or_results)

# STEP 6: SAVE REVISED RESULTS

write.csv(
  combined_or_results,
  file.path(
    results_dir,
    "13_07_Crude_and_Adjusted_OR_Revised.csv"
  ),
  row.names = FALSE
)

# STEP 7: SAVE REVISED MODEL

saveRDS(
  adjusted_model,
  file.path(
    clean_dir,
    "pneumonia_logistic_model_revised.RDS"
  )
)

# STEP 8: MODEL SUMMARY

revised_model_information <- data.frame(
  Indicator = c(
    "Model sample size",
    "Pneumonia cases",
    "Non-pneumonia cases",
    "Number of coefficients",
    "AIC",
    "Null deviance",
    "Residual deviance"
  ),
  Value = c(
    nrow(model_data_corrected),
    sum(model_data_corrected$pneumonia_binary == 1),
    sum(model_data_corrected$pneumonia_binary == 0),
    length(coef(adjusted_model)),
    AIC(adjusted_model),
    adjusted_model$null.deviance,
    adjusted_model$deviance
  )
)

print(revised_model_information)

write.csv(
  revised_model_information,
  file.path(
    results_dir,
    "13_08_Revised_Model_Information.csv"
  ),
  row.names = FALSE
)

message(
  "FILE 13 CORRECTION COMPLETED SUCCESSFULLY."
)




# ============================================================
# FILE 13: FINAL CORRECTION
# CRUDE OR AND ADJUSTED OR
# ============================================================

library(dplyr)

# STEP 1: LOAD INTEGRATED DATA

analysis_data <- readRDS(
  file.path(
    getwd(),
    "03_Clean_Data",
    "participant_contact_integrated.RDS"
  )
)

# STEP 2: PREPARE VARIABLES

analysis_data <- analysis_data %>%
  mutate(
    pneumonia = as.logical(pneumonia),
    
    participant_sex = factor(
      participant_sex,
      levels = c("female", "male")
    ),
    
    participant_age_group_sample = factor(
      participant_age_group_sample,
      levels = c("<2", "2-5", "6-14",
                 "15-29", "30-49", "50+")
    ),
    
    contacts_total = as.numeric(contacts_total)
  ) %>%
  filter(
    !is.na(pneumonia),
    !is.na(participant_sex),
    !is.na(participant_age_group_sample),
    !is.na(contacts_total)
  ) %>%
  mutate(
    participant_sex = relevel(
      participant_sex,
      ref = "female"
    ),
    
    participant_age_group_sample = relevel(
      participant_age_group_sample,
      ref = "15-29"
    )
  )

# STEP 3: CHECK ANALYSIS SAMPLE

cat("\nFINAL REGRESSION SAMPLE\n")

cat("Total participants:", nrow(analysis_data), "\n")

print(table(analysis_data$pneumonia))

# STEP 4: CRUDE LOGISTIC REGRESSION MODELS

crude_sex_model <- glm(
  pneumonia ~ participant_sex,
  data = analysis_data,
  family = binomial
)

crude_age_model <- glm(
  pneumonia ~ participant_age_group_sample,
  data = analysis_data,
  family = binomial
)

crude_contact_model <- glm(
  pneumonia ~ contacts_total,
  data = analysis_data,
  family = binomial
)

# STEP 5: ADJUSTED LOGISTIC REGRESSION MODEL

adjusted_model <- glm(
  pneumonia ~ participant_sex +
    participant_age_group_sample +
    contacts_total,
  data = analysis_data,
  family = binomial
)

# STEP 6: CREATE ODDS RATIO EXTRACTION FUNCTION

extract_or <- function(model, model_name) {
  
  coefficient_table <- summary(model)$coefficients
  
  coefficient_table <- coefficient_table[
    rownames(coefficient_table) != "(Intercept)",
    ,
    drop = FALSE
  ]
  
  results <- data.frame(
    Variable = rownames(coefficient_table),
    Model = model_name,
    OR = exp(coefficient_table[, "Estimate"]),
    Lower_95_CI = exp(
      coefficient_table[, "Estimate"] -
        1.96 * coefficient_table[, "Std. Error"]
    ),
    Upper_95_CI = exp(
      coefficient_table[, "Estimate"] +
        1.96 * coefficient_table[, "Std. Error"]
    ),
    P_value = coefficient_table[, "Pr(>|z|)"],
    row.names = NULL
  )
  
  results %>%
    mutate(
      OR = round(OR, 3),
      Lower_95_CI = round(Lower_95_CI, 3),
      Upper_95_CI = round(Upper_95_CI, 3),
      P_value = signif(P_value, 3)
    )
}

# STEP 7: EXTRACT CRUDE OR

crude_or_results <- bind_rows(
  extract_or(crude_sex_model, "Crude OR"),
  extract_or(crude_age_model, "Crude OR"),
  extract_or(crude_contact_model, "Crude OR")
)

# STEP 8: EXTRACT ADJUSTED OR

adjusted_or_results <- extract_or(
  adjusted_model,
  "Adjusted OR"
)

# STEP 9: COMBINE RESULTS

final_or_results <- bind_rows(
  crude_or_results,
  adjusted_or_results
)

print(final_or_results)

# STEP 10: SAVE NEW RESULTS
# Existing files are preserved.

output_file <- file.path(
  getwd(),
  "04_Results_Tables",
  "13_09_Final_Crude_and_Adjusted_OR.csv"
)

if (!file.exists(output_file)) {
  write.csv(
    final_or_results,
    output_file,
    row.names = FALSE
  )
  message("New regression results saved.")
} else {
  message("Existing correction file preserved: ", output_file)
}

# STEP 11: SAVE ADJUSTED MODEL

model_file <- file.path(
  getwd(),
  "03_Clean_Data",
  "pneumonia_final_adjusted_model.RDS"
)

if (!file.exists(model_file)) {
  saveRDS(adjusted_model, model_file)
  message("Adjusted model saved.")
} else {
  message("Existing model file preserved.")
}

# STEP 12: MODEL INFORMATION

cat("\nADJUSTED MODEL INFORMATION\n")

print(summary(adjusted_model))

cat("\nAIC:", AIC(adjusted_model), "\n")

cat("\nFILE 13 REGRESSION CORRECTION COMPLETED\n")




# ============================================
# FILE 16: LOGISTIC MODEL DIAGNOSTICS
# ============================================

# 1. CHECK MULTICOLLINEARITY

predictor_data <- analysis_data %>%
  select(
    participant_sex,
    participant_age_group_sample,
    contacts_total
  )

vif_values <- sapply(
  names(predictor_data),
  function(variable) {
    
    other_variables <- setdiff(
      names(predictor_data),
      variable
    )
    
    auxiliary_model <- lm(
      as.formula(
        paste(
          "as.numeric(",
          variable,
          ") ~",
          paste(other_variables, collapse = " + ")
        )
      ),
      data = predictor_data
    )
    
    1 / (1 - summary(auxiliary_model)$r.squared)
  }
)

print(round(vif_values, 3))

# 2. CHECK PREDICTED PROBABILITIES

predicted_probability <- predict(
  adjusted_model,
  type = "response"
)

summary(predicted_probability)

# 3. CHECK MODEL CONVERGENCE

cat(
  "\nModel converged:",
  adjusted_model$converged,
  "\n"
)

cat(
  "\nNumber of observations:",
  nobs(adjusted_model),
  "\n"
)


