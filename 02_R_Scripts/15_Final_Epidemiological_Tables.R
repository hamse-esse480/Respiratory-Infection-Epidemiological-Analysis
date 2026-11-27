
# ============================================================
# FILE 15: FINAL EPIDEMIOLOGICAL TABLES
# Project: Digaale IDP Camp, Somaliland
# ============================================================

library(dplyr)
library(tidyr)

# ============================================================
# STEP 1: SET PROJECT DIRECTORIES
# ============================================================

project_dir <- getwd()

clean_dir <- file.path(project_dir, "03_Clean_Data")
results_dir <- file.path(project_dir, "04_Results_Tables")

dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

# ============================================================
# STEP 2: LOAD CLEANED DATASETS
# ============================================================

participant_data_clean <- readRDS(
  file.path(clean_dir, "participant_data_clean.RDS")
)

household_data_clean <- readRDS(
  file.path(clean_dir, "household_data_clean.RDS")
)

contact_data_contactors_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactors_clean.RDS")
)

contact_data_contactees_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactees_clean.RDS")
)

nutrition_data_clean <- readRDS(
  file.path(clean_dir, "nutrition_data_clean.RDS")
)

# ============================================================
# STEP 3: CREATE SAFE SAVE FUNCTION
# Existing files will NOT be overwritten.
# ============================================================

save_final_table <- function(data, filename) {
  
  output_path <- file.path(results_dir, filename)
  
  if (file.exists(output_path)) {
    
    message("Existing file preserved: ", filename)
    
  } else {
    
    write.csv(
      data,
      output_path,
      row.names = FALSE,
      na = ""
    )
    
    message("Saved: ", filename)
  }
}

# ============================================================
# STEP 4: CREATE REUSABLE FREQUENCY TABLE FUNCTION
# ============================================================

make_frequency_table <- function(data, variable) {
  
  if (!variable %in% names(data)) {
    return(NULL)
  }
  
  data %>%
    filter(!is.na(.data[[variable]])) %>%
    count(Category = .data[[variable]], name = "Frequency") %>%
    mutate(
      Percentage = round(
        Frequency / sum(Frequency) * 100, 1
      ),
      Variable = variable
    ) %>%
    select(
      Variable,
      Category,
      Frequency,
      Percentage
    )
}

# ============================================================
# STEP 5: PARTICIPANT CHARACTERISTICS
# ============================================================

participant_variables <- c(
  "participant_sex",
  "participant_age_group_sample",
  "stype",
  "occupation"
)

participant_tables <- lapply(
  participant_variables,
  function(x) make_frequency_table(
    participant_data_clean, x
  )
)

participant_tables <- Filter(
  Negate(is.null),
  participant_tables
)

table_15_01_participant <- bind_rows(
  participant_tables
)

print(table_15_01_participant)

save_final_table(
  table_15_01_participant,
  "15_01_Final_Participant_Characteristics.csv"
)

# ============================================================
# STEP 6: PNEUMONIA OUTCOME SUMMARY
# ============================================================

table_15_02_pneumonia <- participant_data_clean %>%
  filter(!is.na(pneumonia)) %>%
  count(pneumonia, name = "Frequency") %>%
  mutate(
    Pneumonia_Status = case_when(
      pneumonia == TRUE ~ "Yes",
      pneumonia == FALSE ~ "No",
      TRUE ~ as.character(pneumonia)
    ),
    Percentage = round(
      Frequency / sum(Frequency) * 100, 1
    )
  ) %>%
  select(
    Pneumonia_Status,
    Frequency,
    Percentage
  )

print(table_15_02_pneumonia)

save_final_table(
  table_15_02_pneumonia,
  "15_02_Final_Pneumonia_Outcome.csv"
)

# ============================================================
# STEP 7: PNEUMONIA BY SEX AND AGE GROUP
# ============================================================

make_pneumonia_cross_table <- function(data, variable) {
  
  if (!all(c(variable, "pneumonia") %in% names(data))) {
    return(NULL)
  }
  
  data %>%
    filter(
      !is.na(.data[[variable]]),
      !is.na(pneumonia)
    ) %>%
    mutate(
      Pneumonia_Status = ifelse(
        pneumonia == TRUE, "Yes", "No"
      )
    ) %>%
    count(
      Category = .data[[variable]],
      Pneumonia_Status,
      name = "Frequency"
    ) %>%
    group_by(Category) %>%
    mutate(
      Row_Percentage = round(
        Frequency / sum(Frequency) * 100, 1
      )
    ) %>%
    ungroup() %>%
    mutate(Variable = variable) %>%
    select(
      Variable,
      Category,
      Pneumonia_Status,
      Frequency,
      Row_Percentage
    )
}

pneumonia_sex <- make_pneumonia_cross_table(
  participant_data_clean,
  "participant_sex"
)

pneumonia_age <- make_pneumonia_cross_table(
  participant_data_clean,
  "participant_age_group_sample"
)

table_15_03_pneumonia_by_groups <- bind_rows(
  pneumonia_sex,
  pneumonia_age
)

print(table_15_03_pneumonia_by_groups)

save_final_table(
  table_15_03_pneumonia_by_groups,
  "15_03_Pneumonia_by_Sex_and_Age.csv"
)

# ============================================================
# STEP 8: SOCIAL CONTACTOR CHARACTERISTICS
# ============================================================

contactor_variables <- c(
  "participant_sex",
  "contacts_day",
  "contacts_other_est"
)

contactor_tables <- lapply(
  contactor_variables,
  function(x) make_frequency_table(
    contact_data_contactors_clean, x
  )
)

contactor_tables <- Filter(
  Negate(is.null),
  contactor_tables
)

table_15_04_contactor_characteristics <- bind_rows(
  contactor_tables
)

print(table_15_04_contactor_characteristics)

save_final_table(
  table_15_04_contactor_characteristics,
  "15_04_Social_Contactor_Characteristics.csv"
)

# ============================================================
# STEP 9: SOCIAL CONTACT NUMBER SUMMARY
# ============================================================

table_15_05_contact_number <- contact_data_contactors_clean %>%
  summarise(
    N = sum(!is.na(contacts_total)),
    Mean = round(mean(contacts_total, na.rm = TRUE), 2),
    SD = round(sd(contacts_total, na.rm = TRUE), 2),
    Median = median(contacts_total, na.rm = TRUE),
    Q1 = quantile(
      contacts_total, 0.25, na.rm = TRUE
    ),
    Q3 = quantile(
      contacts_total, 0.75, na.rm = TRUE
    ),
    Minimum = min(contacts_total, na.rm = TRUE),
    Maximum = max(contacts_total, na.rm = TRUE)
  )

print(table_15_05_contact_number)

save_final_table(
  table_15_05_contact_number,
  "15_05_Social_Contact_Number_Summary.csv"
)

# ============================================================
# STEP 10: SOCIAL CONTACTEE CHARACTERISTICS
# ============================================================

contactee_data_final <- contact_data_contactees_clean %>%
  mutate(
    contact_age_group = case_when(
      is.na(contact_age) ~ NA_character_,
      contact_age < 2 ~ "<2",
      contact_age < 6 ~ "2-5",
      contact_age < 15 ~ "6-14",
      contact_age < 30 ~ "15-29",
      contact_age < 50 ~ "30-49",
      contact_age >= 50 ~ "50+"
    )
  )

contactee_variables <- c(
  "contact_age_group",
  "contact_sex",
  "contact_type",
  "contact_relationship",
  "contact_setting",
  "contact_frequency",
  "contact_duration",
  "contact_city"
)

contactee_tables <- lapply(
  contactee_variables,
  function(x) make_frequency_table(
    contactee_data_final, x
  )
)

contactee_tables <- Filter(
  Negate(is.null),
  contactee_tables
)

table_15_06_contactee_characteristics <- bind_rows(
  contactee_tables
)

print(table_15_06_contactee_characteristics)

save_final_table(
  table_15_06_contactee_characteristics,
  "15_06_Social_Contactee_Characteristics.csv"
)

# ============================================================
# STEP 11: HOUSEHOLD CHARACTERISTICS
# Only present and consenting households are included.
# ============================================================

household_valid <- household_data_clean %>%
  filter(
    household_present == "yes",
    household_consent == "yes"
  )

household_variables <- c(
  "water_source",
  "house_leakage",
  "house_draft",
  "house_fuel",
  "house_ventilation",
  "house_settle"
)

household_tables <- lapply(
  household_variables,
  function(x) make_frequency_table(
    household_valid, x
  )
)

household_tables <- Filter(
  Negate(is.null),
  household_tables
)

table_15_07_household_characteristics <- bind_rows(
  household_tables
)

print(table_15_07_household_characteristics)

save_final_table(
  table_15_07_household_characteristics,
  "15_07_Final_Household_Characteristics.csv"
)

# ============================================================
# STEP 12: HOUSEHOLD SIZE SUMMARY
# ============================================================

table_15_08_household_size <- household_valid %>%
  summarise(
    N = sum(!is.na(household_members)),
    Mean = round(
      mean(household_members, na.rm = TRUE), 2
    ),
    SD = round(
      sd(household_members, na.rm = TRUE), 2
    ),
    Median = median(
      household_members, na.rm = TRUE
    ),
    Minimum = min(
      household_members, na.rm = TRUE
    ),
    Maximum = max(
      household_members, na.rm = TRUE
    )
  )

print(table_15_08_household_size)

save_final_table(
  table_15_08_household_size,
  "15_08_Household_Size_Summary.csv"
)

# ============================================================
# STEP 13: CHILD NUTRITION CHARACTERISTICS
# ============================================================

nutrition_final <- nutrition_data_clean %>%
  mutate(
    age_months = participant_age_days / 30.4375,
    
    nutrition_age_group = case_when(
      is.na(age_months) ~ NA_character_,
      age_months >= 6 & age_months < 12 ~ "6-11 months",
      age_months >= 12 & age_months < 24 ~ "12-23 months",
      age_months >= 24 & age_months <= 59 ~ "24-59 months",
      TRUE ~ NA_character_
    ),
    
    muac_classification = case_when(
      is.na(muac) ~ NA_character_,
      muac < 11.5 ~ "Severe MUAC category",
      muac < 12.5 ~ "Moderate MUAC category",
      muac >= 12.5 ~ "Normal MUAC category"
    )
  ) %>%
  filter(
    participant_consent == "yes",
    age_months >= 6,
    age_months <= 59
  )

nutrition_variables <- c(
  "participant_sex",
  "nutrition_age_group",
  "muac_classification",
  "oedema"
)

nutrition_tables <- lapply(
  nutrition_variables,
  function(x) make_frequency_table(
    nutrition_final, x
  )
)

nutrition_tables <- Filter(
  Negate(is.null),
  nutrition_tables
)

table_15_09_child_nutrition <- bind_rows(
  nutrition_tables
)

print(table_15_09_child_nutrition)

save_final_table(
  table_15_09_child_nutrition,
  "15_09_Final_Child_Nutrition.csv"
)

# ============================================================
# STEP 14: FINAL TABLE INVENTORY
# ============================================================

final_table_files <- list.files(
  results_dir,
  pattern = "^15_.*\\.csv$",
  full.names = TRUE
)

final_table_check <- data.frame(
  File = basename(final_table_files),
  File_Size_KB = round(
    file.info(final_table_files)$size / 1024, 2
  ),
  Saved = file.exists(final_table_files)
)

print(final_table_check)

cat(
  "\nTotal final tables:",
  nrow(final_table_check),
  "\n"
)

save_final_table(
  final_table_check,
  "15_10_Final_Table_Saved_Check.csv"
)

# ============================================================
# END OF FILE 15
# ============================================================

cat("\nFILE 15: FINAL EPIDEMIOLOGICAL TABLES COMPLETED\n")





# ============================================
# FILE 15: CORRECT FINAL TABLE INVENTORY
# ============================================

expected_tables <- c(
  "15_01_Final_Participant_Characteristics.csv",
  "15_02_Final_Pneumonia_Outcome.csv",
  "15_03_Pneumonia_by_Sex_and_Age.csv",
  "15_04_Social_Contactor_Characteristics.csv",
  "15_05_Social_Contact_Number_Summary.csv",
  "15_06_Social_Contactee_Characteristics.csv",
  "15_07_Final_Household_Characteristics.csv",
  "15_08_Household_Size_Summary.csv",
  "15_09_Final_Child_Nutrition.csv"
)

final_table_check <- data.frame(
  File = expected_tables,
  Saved = file.exists(
    file.path(results_dir, expected_tables)
  )
)

final_table_check$File_Size_KB <- round(
  file.info(
    file.path(results_dir, expected_tables)
  )$size / 1024,
  2
)

print(final_table_check)

cat(
  "\nExpected tables:",
  length(expected_tables),
  "\nSuccessfully saved:",
  sum(final_table_check$Saved),
  "\n"
)

write.csv(
  final_table_check,
  file.path(
    results_dir,
    "15_10_Final_Table_Saved_Check.csv"
  ),
  row.names = FALSE
)
