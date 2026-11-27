
# ============================================================
# FILE 12: INTEGRATED EPIDEMIOLOGICAL ANALYSIS
# PROJECT: DIGAALE IDP CAMP, SOMALILAND
# ============================================================

library(dplyr)

# ============================================================
# STEP 1: SET PROJECT DIRECTORIES
# ============================================================

results_dir <- "04_Results_Tables"
clean_dir <- "03_Clean_Data"

# Preserve existing result files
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
# STEP 3: CHECK DATASET DIMENSIONS
# ============================================================

dataset_dimensions <- data.frame(
  Dataset = c(
    "Participant",
    "Household",
    "Contactors",
    "Contactees",
    "Nutrition"
  ),
  Records = c(
    nrow(participant_data_clean),
    nrow(household_data_clean),
    nrow(contact_data_contactors_clean),
    nrow(contact_data_contactees_clean),
    nrow(nutrition_data_clean)
  ),
  Variables = c(
    ncol(participant_data_clean),
    ncol(household_data_clean),
    ncol(contact_data_contactors_clean),
    ncol(contact_data_contactees_clean),
    ncol(nutrition_data_clean)
  )
)

print(dataset_dimensions)

save_if_new(
  dataset_dimensions,
  "12_01_Integrated_Dataset_Dimensions.csv"
)

# ============================================================
# STEP 4: SUMMARIZE SOCIAL CONTACTS BY CONTACTOR
# CORRECTED CONTACT TYPE CATEGORIES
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
    
    female_contactees = sum(
      contact_sex == "female",
      na.rm = TRUE
    ),
    
    male_contactees = sum(
      contact_sex == "male",
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(head(contactee_summary))

# CHECK TOTAL CONTACTS

sum(contactee_summary$total_contactees)

sum(contactee_summary$physical_contacts)

sum(contactee_summary$nonphysical_contacts)

# ============================================================
# STEP 5: INTEGRATE PARTICIPANT, CONTACTOR
#         AND CONTACTEE DATA
# ============================================================

contactor_selected <- contact_data_contactors_clean %>%
  select(
    id,
    contacts_day,
    contacts_total,
    contacts_other_est,
    pw,
    contacts_date
  ) %>%
  rename(contactor_id = id)

participant_contact_integrated <- participant_data_clean %>%
  left_join(
    contactor_selected,
    by = "contactor_id"
  ) %>%
  left_join(
    contactee_summary,
    by = "contactor_id"
  ) %>%
  mutate(
    total_contactees = coalesce(
      total_contactees,
      0L
    ),
    physical_contacts = coalesce(
      physical_contacts,
      0L
    ),
    nonphysical_contacts = coalesce(
      nonphysical_contacts,
      0L
    ),
    female_contactees = coalesce(
      female_contactees,
      0L
    ),
    male_contactees = coalesce(
      male_contactees,
      0L
    )
  )

print(dim(participant_contact_integrated))

print(head(participant_contact_integrated))

# Check participant records retained
stopifnot(
  nrow(participant_contact_integrated) ==
    nrow(participant_data_clean)
)

# Save integrated participant-contact dataset
integrated_file <- file.path(
  clean_dir,
  "participant_contact_integrated.RDS"
)

if (!file.exists(integrated_file)) {
  saveRDS(
    participant_contact_integrated,
    integrated_file
  )
  message("Integrated participant-contact dataset saved.")
} else {
  message("Existing integrated dataset preserved.")
}

# ============================================================
# STEP 6: INTEGRATE HOUSEHOLD AND NUTRITION DATA
# ============================================================

household_nutrition_integrated <- nutrition_data_clean %>%
  left_join(
    household_data_clean,
    by = c("household_id" = "id")
  )

print(dim(household_nutrition_integrated))

print(head(household_nutrition_integrated))

# Check all nutrition records retained
stopifnot(
  nrow(household_nutrition_integrated) ==
    nrow(nutrition_data_clean)
)

# Save integrated household-nutrition dataset
nutrition_file <- file.path(
  clean_dir,
  "household_nutrition_integrated.RDS"
)

if (!file.exists(nutrition_file)) {
  saveRDS(
    household_nutrition_integrated,
    nutrition_file
  )
  message("Integrated household-nutrition dataset saved.")
} else {
  message("Existing integrated dataset preserved.")
}

# ============================================================
# STEP 7: CHECK INTEGRATION QUALITY
# ============================================================

integration_quality <- data.frame(
  
  Indicator = c(
    "Participant records",
    "Integrated participant-contact records",
    "Participant records without contactor match",
    "Contactee summary records",
    "Nutrition records",
    "Integrated household-nutrition records",
    "Nutrition records with missing household ID",
    "Nutrition records without household match"
  ),
  
  Frequency = c(
    
    nrow(participant_data_clean),
    
    nrow(participant_contact_integrated),
    
    sum(
      is.na(participant_contact_integrated$contacts_total)
    ),
    
    nrow(contactee_summary),
    
    nrow(nutrition_data_clean),
    
    nrow(household_nutrition_integrated),
    
    sum(
      is.na(nutrition_data_clean$household_id)
    ),
    
    sum(
      is.na(household_nutrition_integrated$household_present)
    )
  )
)

print(integration_quality)

save_if_new(
  integration_quality,
  "12_02_Integration_Quality_Check.csv"
)

# ============================================================
# STEP 8: FINAL INTEGRATED DATASET SUMMARY
# ============================================================

final_integration_summary <- data.frame(
  
  Integrated_Dataset = c(
    "Participant_Contactor_Contactee",
    "Household_Nutrition"
  ),
  
  Records = c(
    nrow(participant_contact_integrated),
    nrow(household_nutrition_integrated)
  ),
  
  Variables = c(
    ncol(participant_contact_integrated),
    ncol(household_nutrition_integrated)
  )
)

print(final_integration_summary)

save_if_new(
  final_integration_summary,
  "12_03_Final_Integration_Summary.csv"
)

# ============================================================
# END OF FILE 12
# ============================================================

message("FILE 12: INTEGRATED ANALYSIS COMPLETED.")




# ============================================================
# CHECK CONTACT TYPE CATEGORIES
# ============================================================

unique(contact_data_contactees_clean$contact_type)

table(
  contact_data_contactees_clean$contact_type,
  useNA = "ifany"
)