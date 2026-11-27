
# ============================================================
# FILE 10: RESPIRATORY INFECTION ANALYSIS
# PROJECT:
# Respiratory Infection Risk Factors, Social Contacts
# and Child Nutrition in Digaale IDP Camp, Somaliland
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)


# ============================================================
# STEP 2: SET PROJECT DIRECTORIES
# ============================================================

project_dir <- getwd()

clean_dir <- file.path(
  project_dir,
  "03_Clean_Data"
)

results_dir <- file.path(
  project_dir,
  "04_Results_Tables"
)

if (!dir.exists(results_dir)) {
  dir.create(results_dir, recursive = TRUE)
}


# ============================================================
# STEP 3: LOAD CLEANED PARTICIPANT DATA
# ============================================================

participant_data_clean <- readRDS(
  file.path(
    clean_dir,
    "participant_data_clean.RDS"
  )
)


# ============================================================
# STEP 4: CHECK DATASET DIMENSIONS AND VARIABLES
# ============================================================

cat("\nPARTICIPANT DATASET DIMENSIONS\n")

dim(participant_data_clean)

cat("\nVARIABLE NAMES\n")

names(participant_data_clean)


# ============================================================
# STEP 5: CHECK PNEUMONIA VARIABLES
# ============================================================

cat("\nPNEUMONIA STATUS\n")

table(
  participant_data_clean$pneumonia,
  useNA = "ifany"
)


cat("\nPNEUMONIA STATUS BY SEX\n")

table(
  participant_data_clean$participant_sex,
  participant_data_clean$pneumonia,
  useNA = "ifany"
)


cat("\nPNEUMONIA STATUS BY AGE GROUP\n")

table(
  participant_data_clean$participant_age_group_sample,
  participant_data_clean$pneumonia,
  useNA = "ifany"
)


# ============================================================
# STEP 6: CREATE SAFE TABLE SAVING FUNCTION
# PRESERVE EXISTING RESULTS
# ============================================================

save_if_new <- function(data, filename) {
  
  file_path <- file.path(
    results_dir,
    filename
  )
  
  if (!file.exists(file_path)) {
    
    write.csv(
      data,
      file_path,
      row.names = FALSE
    )
    
    message("Saved: ", filename)
    
  } else {
    
    message(
      "Existing file preserved: ",
      filename
    )
    
  }
}


# ============================================================
# STEP 7: CREATE PNEUMONIA STATUS VARIABLE
# ============================================================

participant_data_clean <- participant_data_clean %>%
  mutate(
    pneumonia_status = case_when(
      
      pneumonia == TRUE ~ "Yes",
      
      pneumonia == FALSE ~ "No",
      
      TRUE ~ NA_character_
    )
  )


# ============================================================
# STEP 8: OVERALL PNEUMONIA STATUS
# ============================================================

pneumonia_overall <- participant_data_clean %>%
  filter(!is.na(pneumonia_status)) %>%
  count(
    pneumonia_status,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(pneumonia_overall)

save_if_new(
  pneumonia_overall,
  "10_RESP_01_Overall_Pneumonia_Status.csv"
)


# ============================================================
# STEP 9: PNEUMONIA BY SEX
# ============================================================

pneumonia_by_sex <- participant_data_clean %>%
  filter(
    !is.na(participant_sex),
    !is.na(pneumonia_status)
  ) %>%
  count(
    participant_sex,
    pneumonia_status,
    name = "Frequency"
  ) %>%
  group_by(participant_sex) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  ) %>%
  ungroup()

print(pneumonia_by_sex)

save_if_new(
  pneumonia_by_sex,
  "10_RESP_02_Pneumonia_By_Sex.csv"
)


# ============================================================
# STEP 10: PNEUMONIA BY AGE GROUP
# ============================================================

pneumonia_by_age <- participant_data_clean %>%
  filter(
    !is.na(participant_age_group_sample),
    !is.na(pneumonia_status)
  ) %>%
  count(
    participant_age_group_sample,
    pneumonia_status,
    name = "Frequency"
  ) %>%
  group_by(participant_age_group_sample) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  ) %>%
  ungroup()

print(pneumonia_by_age)

save_if_new(
  pneumonia_by_age,
  "10_RESP_03_Pneumonia_By_Age_Group.csv"
)


# ============================================================
# STEP 11: PNEUMONIA TIMING AMONG REPORTED CASES
# ============================================================

# This analysis includes participants with pneumonia = TRUE.
# Missing timing among participants without pneumonia is
# structural and is not treated as ordinary missing data.

pneumonia_timing <- participant_data_clean %>%
  filter(
    pneumonia_status == "Yes",
    !is.na(morbidities_pneumonia_time)
  ) %>%
  count(
    morbidities_pneumonia_time,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(pneumonia_timing)

save_if_new(
  pneumonia_timing,
  "10_RESP_04_Pneumonia_Timing_Among_Reported_Cases.csv"
)


# ============================================================
# STEP 12: CREATE CONTINGENCY TABLE - SEX AND PNEUMONIA
# ============================================================

sex_pneumonia_table <- table(
  participant_data_clean$participant_sex,
  participant_data_clean$pneumonia_status
)

cat("\nSEX AND PNEUMONIA CONTINGENCY TABLE\n")

print(sex_pneumonia_table)


# ============================================================
# STEP 13: CHI-SQUARE TEST - SEX AND PNEUMONIA
# ============================================================

chi_sex <- chisq.test(
  sex_pneumonia_table,
  correct = FALSE
)

cat("\nCHI-SQUARE TEST: SEX AND PNEUMONIA\n")

print(chi_sex)

cat("\nEXPECTED FREQUENCIES\n")

print(chi_sex$expected)


# ============================================================
# STEP 14: CREATE CONTINGENCY TABLE - AGE AND PNEUMONIA
# ============================================================

age_pneumonia_table <- table(
  participant_data_clean$participant_age_group_sample,
  participant_data_clean$pneumonia_status
)

cat("\nAGE GROUP AND PNEUMONIA CONTINGENCY TABLE\n")

print(age_pneumonia_table)


# ============================================================
# STEP 15: CHI-SQUARE TEST - AGE AND PNEUMONIA
# ============================================================

chi_age <- chisq.test(
  age_pneumonia_table,
  correct = FALSE
)

cat("\nCHI-SQUARE TEST: AGE GROUP AND PNEUMONIA\n")

print(chi_age)

cat("\nEXPECTED FREQUENCIES\n")

print(chi_age$expected)


# ============================================================
# STEP 16: CALCULATE CRAMER'S V
# ============================================================

# Cramer's V measures the strength of association
# between two categorical variables.
#
# Formula:
# V = sqrt(Chi-square / (N * minimum dimension))
#
# It ranges from 0 to 1.

calculate_cramers_v <- function(chi_result, contingency_table) {
  
  n <- sum(contingency_table)
  
  dimensions <- dim(contingency_table)
  
  min_dimension <- min(
    dimensions[1] - 1,
    dimensions[2] - 1
  )
  
  v <- sqrt(
    as.numeric(chi_result$statistic) /
      (n * min_dimension)
  )
  
  return(v)
}


# ============================================================
# STEP 17: CRAMER'S V - SEX AND PNEUMONIA
# ============================================================

cramers_v_sex <- calculate_cramers_v(
  chi_sex,
  sex_pneumonia_table
)

cat("\nCRAMER'S V: SEX AND PNEUMONIA\n")

print(cramers_v_sex)


# ============================================================
# STEP 18: CRAMER'S V - AGE GROUP AND PNEUMONIA
# ============================================================

cramers_v_age <- calculate_cramers_v(
  chi_age,
  age_pneumonia_table
)

cat("\nCRAMER'S V: AGE GROUP AND PNEUMONIA\n")

print(cramers_v_age)


# ============================================================
# STEP 19: COMBINE CHI-SQUARE AND CRAMER'S V RESULTS
# ============================================================

association_results <- data.frame(
  
  Variables = c(
    "Sex and Pneumonia",
    "Age Group and Pneumonia"
  ),
  
  Chi_Square = c(
    as.numeric(chi_sex$statistic),
    as.numeric(chi_age$statistic)
  ),
  
  Degrees_of_Freedom = c(
    as.numeric(chi_sex$parameter),
    as.numeric(chi_age$parameter)
  ),
  
  P_Value = c(
    chi_sex$p.value,
    chi_age$p.value
  ),
  
  Cramers_V = c(
    cramers_v_sex,
    cramers_v_age
  ),
  
  Minimum_Expected_Frequency = c(
    min(chi_sex$expected),
    min(chi_age$expected)
  )
  
) %>%
  mutate(
    Chi_Square = round(Chi_Square, 3),
    
    P_Value = signif(P_Value, 4),
    
    Cramers_V = round(Cramers_V, 3),
    
    Minimum_Expected_Frequency = round(
      Minimum_Expected_Frequency,
      2
    )
  )

print(association_results)

save_if_new(
  association_results,
  "10_RESP_05_Chi_Square_and_Cramers_V.csv"
)


# ============================================================
# STEP 20: CHECK ASSOCIATION TEST ASSUMPTIONS
# ============================================================

assumption_check <- data.frame(
  
  Variables = c(
    "Sex and Pneumonia",
    "Age Group and Pneumonia"
  ),
  
  Minimum_Expected = c(
    min(chi_sex$expected),
    min(chi_age$expected)
  ),
  
  Cells_Below_5 = c(
    sum(chi_sex$expected < 5),
    sum(chi_age$expected < 5)
  ),
  
  Total_Cells = c(
    length(chi_sex$expected),
    length(chi_age$expected)
  )
  
) %>%
  mutate(
    Percentage_Below_5 = round(
      Cells_Below_5 / Total_Cells * 100,
      1
    )
  )

print(assumption_check)

save_if_new(
  assumption_check,
  "10_RESP_06_Chi_Square_Assumption_Check.csv"
)


# ============================================================
# STEP 21: PNEUMONIA DATA MISSINGNESS
# ============================================================

pneumonia_missingness <- data.frame(
  
  Variable = c(
    "pneumonia",
    "pneumonia_status",
    "participant_sex",
    "participant_age_group_sample",
    "morbidities_pneumonia_time"
  ),
  
  Total = nrow(
    participant_data_clean
  ),
  
  Missing = c(
    
    sum(is.na(
      participant_data_clean$pneumonia
    )),
    
    sum(is.na(
      participant_data_clean$pneumonia_status
    )),
    
    sum(is.na(
      participant_data_clean$participant_sex
    )),
    
    sum(is.na(
      participant_data_clean$participant_age_group_sample
    )),
    
    sum(is.na(
      participant_data_clean$morbidities_pneumonia_time
    ))
    
  )
  
) %>%
  mutate(
    Missing_Percentage = round(
      Missing / Total * 100,
      1
    )
  )

print(pneumonia_missingness)

save_if_new(
  pneumonia_missingness,
  "10_RESP_07_Pneumonia_Missingness.csv"
)


# ============================================================
# STEP 22: FINAL RESPIRATORY ANALYSIS SUMMARY
# ============================================================

respiratory_final_summary <- data.frame(
  
  Total_Participants = nrow(
    participant_data_clean
  ),
  
  Pneumonia_Yes = sum(
    participant_data_clean$pneumonia_status == "Yes",
    na.rm = TRUE
  ),
  
  Pneumonia_No = sum(
    participant_data_clean$pneumonia_status == "No",
    na.rm = TRUE
  ),
  
  Pneumonia_Missing = sum(
    is.na(
      participant_data_clean$pneumonia_status
    )
  ),
  
  Male_Participants = sum(
    participant_data_clean$participant_sex == "male",
    na.rm = TRUE
  ),
  
  Female_Participants = sum(
    participant_data_clean$participant_sex == "female",
    na.rm = TRUE
  )
  
)

print(respiratory_final_summary)

save_if_new(
  respiratory_final_summary,
  "10_RESP_08_Respiratory_Final_Summary.csv"
)


# ============================================================
# FILE 10 COMPLETED
# ============================================================

cat("\n============================================\n")

cat("FILE 10: RESPIRATORY INFECTION ANALYSIS COMPLETED\n")

cat("============================================\n")
