
# ============================================================
# FILE 09: SOCIAL CONTACTS DESCRIPTIVE ANALYSIS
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

clean_dir <- file.path(project_dir, "03_Clean_Data")

results_dir <- file.path(project_dir, "04_Results_Tables")

if (!dir.exists(results_dir)) {
  dir.create(results_dir, recursive = TRUE)
}


# ============================================================
# STEP 3: LOAD CLEANED DATASETS
# ============================================================

contact_data_contactors_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactors_clean.RDS")
)

contact_data_contactees_clean <- readRDS(
  file.path(clean_dir, "contact_data_contactees_clean.RDS")
)


# ============================================================
# STEP 4: CHECK DATASET DIMENSIONS
# ============================================================

cat("\nCONTACTORS DATASET DIMENSIONS\n")

dim(contact_data_contactors_clean)

cat("\nCONTACTEES DATASET DIMENSIONS\n")

dim(contact_data_contactees_clean)


# ============================================================
# STEP 5: CHECK VARIABLE NAMES
# ============================================================

names(contact_data_contactors_clean)

names(contact_data_contactees_clean)


# ============================================================
# STEP 6: CREATE SAFE TABLE SAVING FUNCTION
# PRESERVE EXISTING RESULTS
# ============================================================

save_if_new <- function(data, filename) {
  
  file_path <- file.path(results_dir, filename)
  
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
# STEP 7: CREATE CATEGORY FREQUENCY FUNCTION
# ============================================================

make_category_table <- function(data, variable) {
  
  data %>%
    filter(!is.na({{ variable }})) %>%
    count({{ variable }}, name = "Frequency") %>%
    mutate(
      Percentage = round(
        Frequency / sum(Frequency) * 100,
        1
      )
    ) %>%
    arrange(desc(Frequency))
}


# ============================================================
# STEP 8: CONTACTORS - SEX DISTRIBUTION
# ============================================================

contactors_sex <- make_category_table(
  contact_data_contactors_clean,
  participant_sex
)

print(contactors_sex)

save_if_new(
  contactors_sex,
  "09_SC_01_Contactors_Sex.csv"
)


# ============================================================
# STEP 9: CONTACTORS - AGE SUMMARY
# ============================================================

contactors_age_summary <- contact_data_contactors_clean %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(
      !is.na(participant_age_years)
    ),
    
    Missing = sum(
      is.na(participant_age_years)
    ),
    
    Mean = round(
      mean(participant_age_years, na.rm = TRUE),
      2
    ),
    
    SD = round(
      sd(participant_age_years, na.rm = TRUE),
      2
    ),
    
    Median = round(
      median(participant_age_years, na.rm = TRUE),
      2
    ),
    
    Q1 = round(
      quantile(
        participant_age_years,
        0.25,
        na.rm = TRUE
      ),
      2
    ),
    
    Q3 = round(
      quantile(
        participant_age_years,
        0.75,
        na.rm = TRUE
      ),
      2
    ),
    
    Minimum = min(
      participant_age_years,
      na.rm = TRUE
    ),
    
    Maximum = max(
      participant_age_years,
      na.rm = TRUE
    )
  )

print(contactors_age_summary)

save_if_new(
  contactors_age_summary,
  "09_SC_02_Contactors_Age_Summary.csv"
)


# ============================================================
# STEP 10: CONTACTORS - NUMBER OF DIRECT CONTACTS
# ============================================================

contacts_total_summary <- contact_data_contactors_clean %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(
      !is.na(contacts_total)
    ),
    
    Missing = sum(
      is.na(contacts_total)
    ),
    
    Mean = round(
      mean(contacts_total, na.rm = TRUE),
      2
    ),
    
    SD = round(
      sd(contacts_total, na.rm = TRUE),
      2
    ),
    
    Median = round(
      median(contacts_total, na.rm = TRUE),
      2
    ),
    
    Q1 = round(
      quantile(contacts_total, 0.25, na.rm = TRUE),
      2
    ),
    
    Q3 = round(
      quantile(contacts_total, 0.75, na.rm = TRUE),
      2
    ),
    
    Minimum = min(
      contacts_total,
      na.rm = TRUE
    ),
    
    Maximum = max(
      contacts_total,
      na.rm = TRUE
    )
  )

print(contacts_total_summary)

save_if_new(
  contacts_total_summary,
  "09_SC_03_Direct_Contacts_Summary.csv"
)


# ============================================================
# STEP 11: CONTACTORS - DAY OF CONTACT REPORTING
# ============================================================

contacts_day_table <- make_category_table(
  contact_data_contactors_clean,
  contacts_day
)

print(contacts_day_table)

save_if_new(
  contacts_day_table,
  "09_SC_04_Contacts_Day.csv"
)


# ============================================================
# STEP 12: CONTACTORS - ESTIMATED INDIRECT CONTACTS
# ============================================================

contacts_other_est_table <- make_category_table(
  contact_data_contactors_clean,
  contacts_other_est
)

print(contacts_other_est_table)

save_if_new(
  contacts_other_est_table,
  "09_SC_05_Indirect_Contacts_Estimate.csv"
)


# ============================================================
# STEP 13: CONTACTEES - SEX DISTRIBUTION
# ============================================================

contactees_sex <- make_category_table(
  contact_data_contactees_clean,
  contact_sex
)

print(contactees_sex)

save_if_new(
  contactees_sex,
  "09_SC_06_Contactees_Sex.csv"
)


# ============================================================
# STEP 14: CONTACTEES - CONTACT TYPE
# ============================================================

contact_type_table <- make_category_table(
  contact_data_contactees_clean,
  contact_type
)

print(contact_type_table)

save_if_new(
  contact_type_table,
  "09_SC_07_Contact_Type.csv"
)


# ============================================================
# STEP 15: CONTACTEES - RELATIONSHIP
# ============================================================

contact_relationship_table <- make_category_table(
  contact_data_contactees_clean,
  contact_relationship
)

print(contact_relationship_table)

save_if_new(
  contact_relationship_table,
  "09_SC_08_Contact_Relationship.csv"
)


# ============================================================
# STEP 16: CONTACTEES - CONTACT FREQUENCY
# ============================================================

contact_frequency_table <- make_category_table(
  contact_data_contactees_clean,
  contact_frequency
)

print(contact_frequency_table)

save_if_new(
  contact_frequency_table,
  "09_SC_09_Contact_Frequency.csv"
)


# ============================================================
# STEP 17: CONTACTEES - CONTACT DURATION
# ============================================================

contact_duration_table <- make_category_table(
  contact_data_contactees_clean,
  contact_duration
)

print(contact_duration_table)

save_if_new(
  contact_duration_table,
  "09_SC_10_Contact_Duration.csv"
)


# ============================================================
# STEP 18: CONTACTEES - CITY DISTRIBUTION
# ============================================================

contact_city_table <- make_category_table(
  contact_data_contactees_clean,
  contact_city
)

print(contact_city_table)

save_if_new(
  contact_city_table,
  "09_SC_11_Contact_City.csv"
)


# ============================================================
# STEP 19: CONTACTEES - AGE SUMMARY
# ============================================================

contactees_age_summary <- contact_data_contactees_clean %>%
  summarise(
    Total = n(),
    
    Non_missing = sum(
      !is.na(contact_age)
    ),
    
    Missing = sum(
      is.na(contact_age)
    ),
    
    Mean = round(
      mean(contact_age, na.rm = TRUE),
      2
    ),
    
    SD = round(
      sd(contact_age, na.rm = TRUE),
      2
    ),
    
    Median = round(
      median(contact_age, na.rm = TRUE),
      2
    ),
    
    Q1 = round(
      quantile(contact_age, 0.25, na.rm = TRUE),
      2
    ),
    
    Q3 = round(
      quantile(contact_age, 0.75, na.rm = TRUE),
      2
    ),
    
    Minimum = min(
      contact_age,
      na.rm = TRUE
    ),
    
    Maximum = max(
      contact_age,
      na.rm = TRUE
    )
  )

print(contactees_age_summary)

save_if_new(
  contactees_age_summary,
  "09_SC_12_Contactees_Age_Summary.csv"
)


# ============================================================
# STEP 20: CONTACTEES - AGE GROUP CLASSIFICATION
# ============================================================

contact_data_contactees_clean <- contact_data_contactees_clean %>%
  mutate(
    contact_age_group = cut(
      contact_age,
      
      breaks = c(
        -Inf,
        1,
        5,
        14,
        29,
        49,
        Inf
      ),
      
      labels = c(
        "<2",
        "2-5",
        "6-14",
        "15-29",
        "30-49",
        "50+"
      ),
      
      right = TRUE
    )
  )


contactees_age_group_table <- make_category_table(
  contact_data_contactees_clean,
  contact_age_group
)

print(contactees_age_group_table)

save_if_new(
  contactees_age_group_table,
  "09_SC_13_Contactees_Age_Group.csv"
)


# ============================================================
# STEP 21: CONTACT SETTING - MULTIPLE RESPONSE ANALYSIS
# ============================================================

# One contactee may report more than one setting.
# Therefore, percentages may add up to more than 100%.

contact_settings <- unlist(
  strsplit(
    as.character(
      contact_data_contactees_clean$contact_setting
    ),
    ";",
    fixed = TRUE
  )
)

contact_settings <- trimws(contact_settings)

contact_settings <- contact_settings[
  !is.na(contact_settings) &
    contact_settings != ""
]

contact_setting_table <- as.data.frame(
  table(contact_settings),
  stringsAsFactors = FALSE
)

names(contact_setting_table) <- c(
  "Contact_Setting",
  "Frequency"
)

contact_setting_table <- contact_setting_table %>%
  mutate(
    Percentage_of_Contactees = round(
      Frequency /
        nrow(contact_data_contactees_clean) * 100,
      1
    )
  ) %>%
  arrange(desc(Frequency))

print(contact_setting_table)

save_if_new(
  contact_setting_table,
  "09_SC_14_Contact_Setting_Multiple_Response.csv"
)


# ============================================================
# STEP 22: NUMBER OF CONTACTEES PER CONTACTOR
# ============================================================

contactees_per_contactor <- contact_data_contactees_clean %>%
  count(
    contactor_id,
    name = "Number_of_Contactees"
  )

contactors_contactee_summary <- contact_data_contactors_clean %>%
  select(id) %>%
  left_join(
    contactees_per_contactor,
    by = c("id" = "contactor_id")
  ) %>%
  mutate(
    Number_of_Contactees = replace_na(
      Number_of_Contactees,
      0L
    )
  )

contactees_per_contactor_summary <- contactors_contactee_summary %>%
  summarise(
    Total_Contactors = n(),
    
    Mean = round(
      mean(Number_of_Contactees),
      2
    ),
    
    SD = round(
      sd(Number_of_Contactees),
      2
    ),
    
    Median = median(
      Number_of_Contactees
    ),
    
    Minimum = min(
      Number_of_Contactees
    ),
    
    Maximum = max(
      Number_of_Contactees
    ),
    
    Zero_Contactees = sum(
      Number_of_Contactees == 0
    )
  )

print(contactees_per_contactor_summary)

save_if_new(
  contactees_per_contactor_summary,
  "09_SC_15_Contactees_Per_Contactor_Summary.csv"
)


# ============================================================
# STEP 23: MISSING DATA SUMMARY
# ============================================================

contactors_missingness <- data.frame(
  Dataset = "Contactors",
  
  Variable = names(
    contact_data_contactors_clean
  ),
  
  Total = nrow(
    contact_data_contactors_clean
  ),
  
  Missing = sapply(
    contact_data_contactors_clean,
    function(x) sum(is.na(x))
  )
)

contactors_missingness <- contactors_missingness %>%
  mutate(
    Missing_Percentage = round(
      Missing / Total * 100,
      1
    )
  )


contactees_missingness <- data.frame(
  Dataset = "Contactees",
  
  Variable = names(
    contact_data_contactees_clean
  ),
  
  Total = nrow(
    contact_data_contactees_clean
  ),
  
  Missing = sapply(
    contact_data_contactees_clean,
    function(x) sum(is.na(x))
  )
)

contactees_missingness <- contactees_missingness %>%
  mutate(
    Missing_Percentage = round(
      Missing / Total * 100,
      1
    )
  )


social_contacts_missingness <- bind_rows(
  contactors_missingness,
  contactees_missingness
)

print(social_contacts_missingness)

save_if_new(
  social_contacts_missingness,
  "09_SC_16_Social_Contacts_Missingness.csv"
)


# ============================================================
# STEP 24: FINAL DATASET SUMMARY
# ============================================================

social_contacts_final_summary <- data.frame(
  
  Dataset = c(
    "Contactors",
    "Contactees"
  ),
  
  Total_Records = c(
    nrow(contact_data_contactors_clean),
    nrow(contact_data_contactees_clean)
  ),
  
  Total_Variables = c(
    ncol(contact_data_contactors_clean),
    ncol(contact_data_contactees_clean)
  )
)

print(social_contacts_final_summary)

save_if_new(
  social_contacts_final_summary,
  "09_SC_17_Social_Contacts_Dataset_Summary.csv"
)


# ============================================================
# FILE 09 COMPLETED
# ============================================================

cat("\n============================================\n")

cat("FILE 09: SOCIAL CONTACTS ANALYSIS COMPLETED\n")

cat("============================================\n")
