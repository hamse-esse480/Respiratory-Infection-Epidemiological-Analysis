
# ============================================================
# FILE 11: CHILD NUTRITION ANALYSIS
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
# STEP 3: LOAD CLEANED NUTRITION DATA
# ============================================================

nutrition_data_clean <- readRDS(
  file.path(
    clean_dir,
    "nutrition_data_clean.RDS"
  )
)


# ============================================================
# STEP 4: CHECK DATASET DIMENSIONS AND VARIABLES
# ============================================================

cat("\nNUTRITION DATASET DIMENSIONS\n")

dim(nutrition_data_clean)

cat("\nVARIABLE NAMES\n")

names(nutrition_data_clean)

cat("\nDATA STRUCTURE\n")

str(nutrition_data_clean)


# ============================================================
# STEP 5: CHECK CONSENT STATUS
# ============================================================

cat("\nPARTICIPANT CONSENT STATUS\n")

print(
  table(
    nutrition_data_clean$participant_consent,
    useNA = "ifany"
  )
)


# ============================================================
# STEP 6: SELECT CONSENTED PARTICIPANTS
# ============================================================

nutrition_analysis <- nutrition_data_clean %>%
  filter(
    tolower(as.character(participant_consent)) == "yes"
  )

cat("\nCONSENTED NUTRITION PARTICIPANTS\n")

dim(nutrition_analysis)


# Save eligible dataset without overwriting an existing file

eligible_file <- file.path(
  clean_dir,
  "nutrition_analysis_eligible.RDS"
)

if (!file.exists(eligible_file)) {
  
  saveRDS(
    nutrition_analysis,
    eligible_file
  )
  
  message("Eligible nutrition dataset saved.")
  
} else {
  
  message("Existing eligible nutrition dataset preserved.")
  
}


# ============================================================
# STEP 7: CREATE SAFE TABLE SAVING FUNCTION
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
    
    message("Existing file preserved: ", filename)
    
  }
}


# ============================================================
# STEP 8: CREATE AGE IN MONTHS
# ============================================================

nutrition_analysis <- nutrition_analysis %>%
  mutate(
    age_months = participant_age_days / 30.4375
  )

cat("\nAGE IN MONTHS SUMMARY\n")

summary(nutrition_analysis$age_months)


# ============================================================
# STEP 9: CHILD AGE GROUP DISTRIBUTION
# ============================================================

nutrition_analysis <- nutrition_analysis %>%
  mutate(
    nutrition_age_group = cut(
      age_months,
      
      breaks = c(
        -Inf,
        6,
        12,
        24,
        36,
        48,
        60,
        Inf
      ),
      
      labels = c(
        "<6 months",
        "6-11 months",
        "12-23 months",
        "24-35 months",
        "36-47 months",
        "48-59 months",
        "60+ months"
      ),
      
      right = FALSE
    )
  )


nutrition_age_group_table <- nutrition_analysis %>%
  filter(!is.na(nutrition_age_group)) %>%
  count(
    nutrition_age_group,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(nutrition_age_group_table)

save_if_new(
  nutrition_age_group_table,
  "11_NUT_01_Age_Group_Distribution.csv"
)


# ============================================================
# STEP 10: CHILD SEX DISTRIBUTION
# ============================================================

nutrition_sex_table <- nutrition_analysis %>%
  filter(!is.na(participant_sex)) %>%
  count(
    participant_sex,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(nutrition_sex_table)

save_if_new(
  nutrition_sex_table,
  "11_NUT_02_Sex_Distribution.csv"
)


# ============================================================
# STEP 11: ANTHROPOMETRIC DESCRIPTIVE SUMMARY
# ============================================================

anthropometric_variables <- c(
  "participant_age_days",
  "weight",
  "height",
  "muac"
)

anthropometric_summary <- bind_rows(
  lapply(
    anthropometric_variables,
    function(variable) {
      
      x <- nutrition_analysis[[variable]]
      
      data.frame(
        Variable = variable,
        
        Total = length(x),
        
        Non_missing = sum(!is.na(x)),
        
        Missing = sum(is.na(x)),
        
        Mean = round(
          mean(x, na.rm = TRUE),
          2
        ),
        
        SD = round(
          sd(x, na.rm = TRUE),
          2
        ),
        
        Median = round(
          median(x, na.rm = TRUE),
          2
        ),
        
        Q1 = round(
          quantile(x, 0.25, na.rm = TRUE),
          2
        ),
        
        Q3 = round(
          quantile(x, 0.75, na.rm = TRUE),
          2
        ),
        
        Minimum = min(
          x,
          na.rm = TRUE
        ),
        
        Maximum = max(
          x,
          na.rm = TRUE
        )
      )
    }
  )
)

print(anthropometric_summary)

save_if_new(
  anthropometric_summary,
  "11_NUT_03_Anthropometric_Summary.csv"
)


# ============================================================
# STEP 12: WEIGHT DISTRIBUTION
# ============================================================

weight_summary <- nutrition_analysis %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(!is.na(weight)),
    
    Missing = sum(is.na(weight)),
    
    Mean = round(mean(weight, na.rm = TRUE), 2),
    
    SD = round(sd(weight, na.rm = TRUE), 2),
    
    Median = round(median(weight, na.rm = TRUE), 2),
    
    Minimum = min(weight, na.rm = TRUE),
    
    Maximum = max(weight, na.rm = TRUE)
  )

print(weight_summary)

save_if_new(
  weight_summary,
  "11_NUT_04_Weight_Summary.csv"
)


# ============================================================
# STEP 13: HEIGHT DISTRIBUTION
# ============================================================

height_summary <- nutrition_analysis %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(!is.na(height)),
    
    Missing = sum(is.na(height)),
    
    Mean = round(mean(height, na.rm = TRUE), 2),
    
    SD = round(sd(height, na.rm = TRUE), 2),
    
    Median = round(median(height, na.rm = TRUE), 2),
    
    Minimum = min(height, na.rm = TRUE),
    
    Maximum = max(height, na.rm = TRUE)
  )

print(height_summary)

save_if_new(
  height_summary,
  "11_NUT_05_Height_Summary.csv"
)


# ============================================================
# STEP 14: MUAC DISTRIBUTION
# ============================================================

muac_summary <- nutrition_analysis %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(!is.na(muac)),
    
    Missing = sum(is.na(muac)),
    
    Mean = round(mean(muac, na.rm = TRUE), 2),
    
    SD = round(sd(muac, na.rm = TRUE), 2),
    
    Median = round(median(muac, na.rm = TRUE), 2),
    
    Minimum = min(muac, na.rm = TRUE),
    
    Maximum = max(muac, na.rm = TRUE)
  )

print(muac_summary)

save_if_new(
  muac_summary,
  "11_NUT_06_MUAC_Summary.csv"
)


# ============================================================
# STEP 15: MUAC SCREENING CLASSIFICATION
# ============================================================

# Standard MUAC thresholds are intended for children
# aged 6-59 months.
#
# <11.5 cm: Severe acute malnutrition screening category
# 11.5 to <12.5 cm: Moderate acute malnutrition screening
# >=12.5 cm: Not classified as acute malnutrition by MUAC
#
# This is a screening classification, not a final diagnosis.

nutrition_analysis <- nutrition_analysis %>%
  mutate(
    muac_classification = case_when(
      
      is.na(muac) ~ NA_character_,
      
      is.na(age_months) ~ "Age missing - cannot classify",
      
      age_months < 6 ~ "Below 6 months - outside MUAC classification",
      
      age_months >= 60 ~ "60 months or older - outside MUAC classification",
      
      muac < 11.5 ~ "Severe MUAC category",
      
      muac >= 11.5 & muac < 12.5 ~ "Moderate MUAC category",
      
      muac >= 12.5 ~ "Normal MUAC category",
      
      TRUE ~ NA_character_
    )
  )


muac_classification_table <- nutrition_analysis %>%
  filter(!is.na(muac_classification)) %>%
  count(
    muac_classification,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(muac_classification_table)

save_if_new(
  muac_classification_table,
  "11_NUT_07_MUAC_Classification.csv"
)


# ============================================================
# STEP 16: REVIEW CHILDREN WITH MUAC BELOW 12.5 CM
# ============================================================

muac_below_12_5 <- nutrition_analysis %>%
  filter(
    !is.na(muac),
    muac < 12.5
  ) %>%
  select(
    id,
    participant_sex,
    participant_age_days,
    age_months,
    weight,
    height,
    height_type,
    muac,
    oedema
  ) %>%
  arrange(muac)

print(muac_below_12_5)

save_if_new(
  muac_below_12_5,
  "11_NUT_08_MUAC_Below_12_5_Review.csv"
)


# ============================================================
# STEP 17: OEDEMA DISTRIBUTION
# ============================================================

oedema_table <- nutrition_analysis %>%
  filter(!is.na(oedema)) %>%
  count(
    oedema,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(oedema_table)

save_if_new(
  oedema_table,
  "11_NUT_09_Oedema_Distribution.csv"
)


# ============================================================
# STEP 18: HEIGHT TYPE DISTRIBUTION
# ============================================================

height_type_table <- nutrition_analysis %>%
  filter(!is.na(height_type)) %>%
  count(
    height_type,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(height_type_table)

save_if_new(
  height_type_table,
  "11_NUT_10_Height_Type_Distribution.csv"
)


# ============================================================
# STEP 19: HEIGHT/LENGTH MEASUREMENT REVIEW
# ============================================================

# Children younger than 24 months are generally measured
# using recumbent length.
#
# Children aged 24 months or older are generally measured
# using standing height.
#
# These are review flags only. Do not automatically change
# measurements or apply correction without verification.

nutrition_analysis <- nutrition_analysis %>%
  mutate(
    measurement_type = case_when(
      
      tolower(as.character(height_type)) == "height" ~ "H",
      
      tolower(as.character(height_type)) == "length" ~ "L",
      
      TRUE ~ NA_character_
    ),
    
    measurement_review = case_when(
      
      is.na(participant_age_days) |
        is.na(measurement_type) ~ "Cannot assess",
      
      participant_age_days < 731 &
        measurement_type == "H" ~
        "Review: height recorded below 24 months",
      
      participant_age_days >= 731 &
        measurement_type == "L" ~
        "Review: length recorded at 24 months or older",
      
      TRUE ~ "Age-method consistent"
    )
  )


measurement_review_table <- nutrition_analysis %>%
  count(
    measurement_review,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(measurement_review_table)

save_if_new(
  measurement_review_table,
  "11_NUT_11_Height_Length_Review_Summary.csv"
)


# ============================================================
# STEP 20: LIST RECORDS REQUIRING MEASUREMENT REVIEW
# ============================================================

measurement_mismatch <- nutrition_analysis %>%
  filter(
    measurement_review != "Age-method consistent"
  ) %>%
  select(
    id,
    participant_sex,
    participant_age_days,
    age_months,
    weight,
    height,
    height_type,
    muac,
    oedema,
    measurement_review
  )

print(measurement_mismatch)

save_if_new(
  measurement_mismatch,
  "11_NUT_12_Height_Length_Review_Records.csv"
)


# ============================================================
# STEP 21: ANTHROPOMETRIC RANGE REVIEW
# ============================================================

# These are broad data-quality review limits only.
# They are NOT WHO diagnostic cutoffs.

anthropometric_range_review <- nutrition_analysis %>%
  mutate(
    weight_review = case_when(
      
      is.na(weight) ~ "Missing",
      
      weight < 0 | weight > 30 ~ "Review value",
      
      TRUE ~ "Within broad review range"
    ),
    
    height_review = case_when(
      
      is.na(height) ~ "Missing",
      
      height < 40 | height > 130 ~ "Review value",
      
      TRUE ~ "Within broad review range"
    ),
    
    muac_review = case_when(
      
      is.na(muac) ~ "Missing",
      
      muac < 8 | muac > 25 ~ "Review value",
      
      TRUE ~ "Within broad review range"
    )
  ) %>%
  select(
    id,
    participant_age_days,
    weight,
    weight_review,
    height,
    height_review,
    muac,
    muac_review
  )

print(anthropometric_range_review)

save_if_new(
  anthropometric_range_review,
  "11_NUT_13_Anthropometric_Range_Review.csv"
)


# ============================================================
# STEP 22: MISSING DATA SUMMARY
# ============================================================

nutrition_missingness <- data.frame(
  
  Variable = names(nutrition_analysis),
  
  Total = nrow(nutrition_analysis),
  
  Missing = sapply(
    nutrition_analysis,
    function(x) sum(is.na(x))
  )
  
) %>%
  mutate(
    Missing_Percentage = round(
      Missing / Total * 100,
      1
    )
  )

print(nutrition_missingness)

save_if_new(
  nutrition_missingness,
  "11_NUT_14_Nutrition_Missingness.csv"
)


# ============================================================
# STEP 23: CHECK RECORDS WITH MISSING HOUSEHOLD ID
# ============================================================

nutrition_missing_household_id <- nutrition_analysis %>%
  filter(is.na(household_id)) %>%
  select(
    id,
    household_id,
    participant_consent,
    participant_sex,
    participant_age_days
  )

print(nutrition_missing_household_id)

save_if_new(
  nutrition_missing_household_id,
  "11_NUT_15_Missing_Household_ID_Review.csv"
)


# ============================================================
# STEP 24: FINAL NUTRITION DATASET SUMMARY
# ============================================================

nutrition_final_summary <- data.frame(
  
  Total_Records = nrow(nutrition_analysis),
  
  Unique_Children = n_distinct(nutrition_analysis$id),
  
  Male = sum(
    nutrition_analysis$participant_sex == "male",
    na.rm = TRUE
  ),
  
  Female = sum(
    nutrition_analysis$participant_sex == "female",
    na.rm = TRUE
  ),
  
  Missing_Sex = sum(
    is.na(nutrition_analysis$participant_sex)
  ),
  
  Mean_Weight = round(
    mean(nutrition_analysis$weight, na.rm = TRUE),
    2
  ),
  
  Mean_Height = round(
    mean(nutrition_analysis$height, na.rm = TRUE),
    2
  ),
  
  Mean_MUAC = round(
    mean(nutrition_analysis$muac, na.rm = TRUE),
    2
  )
  
)

print(nutrition_final_summary)

save_if_new(
  nutrition_final_summary,
  "11_NUT_16_Nutrition_Final_Summary.csv"
)


# ============================================================
# STEP 25: SAVE ANALYSIS DATASET
# ============================================================

nutrition_analysis_file <- file.path(
  clean_dir,
  "nutrition_analysis_review.RDS"
)

if (!file.exists(nutrition_analysis_file)) {
  
  saveRDS(
    nutrition_analysis,
    nutrition_analysis_file
  )
  
  message("Nutrition analysis dataset saved.")
  
} else {
  
  message("Existing nutrition analysis dataset preserved.")
  
}


# ============================================================
# FILE 11 COMPLETED
# ============================================================

cat("\n============================================\n")

cat("FILE 11: CHILD NUTRITION ANALYSIS COMPLETED\n")

cat("============================================\n")

# ============================================================
# STEP 21: MUAC CLASSIFICATION BY SEX
# ============================================================

muac_by_sex <- nutrition_analysis %>%
  filter(
    !is.na(participant_sex),
    !is.na(muac),
    !is.na(age_months),
    age_months >= 6,
    age_months < 60
  ) %>%
  count(
    participant_sex,
    muac_classification,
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

print(muac_by_sex)

save_if_new(
  muac_by_sex,
  "11_NUT_13_MUAC_By_Sex.csv"
)

# ============================================================
# STEP 22: MUAC CLASSIFICATION BY AGE GROUP
# ============================================================

muac_by_age_group <- nutrition_analysis %>%
  filter(
    !is.na(muac),
    !is.na(age_group),
    !is.na(age_months),
    age_months >= 6,
    age_months < 60
  ) %>%
  count(
    age_group,
    muac_classification,
    name = "Frequency"
  ) %>%
  group_by(age_group) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  ) %>%
  ungroup()

print(muac_by_age_group)

save_if_new(
  muac_by_age_group,
  "11_NUT_14_MUAC_By_Age_Group.csv"
)


# CHECK AGE-RELATED VARIABLE NAMES

names(nutrition_analysis)

# CHECK AGE GROUP VARIABLES

grep(
  "age",
  names(nutrition_analysis),
  value = TRUE,
  ignore.case = TRUE
)


# ============================================================
# STEP 22: MUAC CLASSIFICATION BY AGE GROUP
# ============================================================

muac_by_age_group <- nutrition_analysis %>%
  filter(
    !is.na(muac),
    !is.na(nutrition_age_group),
    !is.na(age_months),
    age_months >= 6,
    age_months < 60
  ) %>%
  count(
    nutrition_age_group,
    muac_classification,
    name = "Frequency"
  ) %>%
  group_by(nutrition_age_group) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  ) %>%
  ungroup()

print(muac_by_age_group)

save_if_new(
  muac_by_age_group,
  "11_NUT_14_MUAC_By_Age_Group.csv"
)





# ============================================================
# STEP 23: OVERALL MUAC CLASSIFICATION
# ELIGIBLE CHILDREN AGED 6-59 MONTHS
# ============================================================

muac_overall_eligible <- nutrition_analysis %>%
  filter(
    !is.na(muac),
    !is.na(age_months),
    age_months >= 6,
    age_months < 60
  ) %>%
  count(
    muac_classification,
    name = "Frequency"
  ) %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100,
      1
    )
  )

print(muac_overall_eligible)

save_if_new(
  muac_overall_eligible,
  "11_NUT_15_Overall_MUAC_Classification.csv"
)