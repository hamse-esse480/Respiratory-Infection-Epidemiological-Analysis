
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 06: DATA VALIDATION
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)


# ============================================================
# STEP 2: LOAD CLEANED DATASETS
# ============================================================

participant_data_clean <- readRDS(
  "03_Clean_Data/participant_data_clean.RDS"
)

household_data_clean <- readRDS(
  "03_Clean_Data/household_data_clean.RDS"
)

contact_data_contactors_clean <- readRDS(
  "03_Clean_Data/contact_data_contactors_clean.RDS"
)

contact_data_contactees_clean <- readRDS(
  "03_Clean_Data/contact_data_contactees_clean.RDS"
)

nutrition_data_clean <- readRDS(
  "03_Clean_Data/nutrition_data_clean.RDS"
)


# ============================================================
# STEP 3: CHECK DATASET DIMENSIONS
# ============================================================

dim(participant_data_clean)

dim(household_data_clean)

dim(contact_data_contactors_clean)

dim(contact_data_contactees_clean)

dim(nutrition_data_clean)


# ============================================================
# STEP 4: VALIDATE PARTICIPANT AND CONTACTOR IDs
# ============================================================

# Check participant IDs

participant_ids <- unique(
  participant_data_clean$contactor_id
)

# Check contactor IDs

contactor_ids <- unique(
  contact_data_contactors_clean$id
)

# Compare participant and contactor IDs

participant_contactor_match <- setequal(
  participant_ids,
  contactor_ids
)

participant_contactor_match


# IDs in participants but not contactors

participant_ids_missing_in_contactors <- setdiff(
  participant_ids,
  contactor_ids
)

participant_ids_missing_in_contactors


# IDs in contactors but not participants

contactor_ids_missing_in_participants <- setdiff(
  contactor_ids,
  participant_ids
)

contactor_ids_missing_in_participants


# ============================================================
# STEP 5: VALIDATE CONTACTEE AND CONTACTOR IDs
# ============================================================

# Unique contactor IDs in contactees

contactee_contactor_ids <- unique(
  contact_data_contactees_clean$contactor_id
)

# IDs in contactees not found in contactors

contactee_ids_missing_in_contactors <- setdiff(
  contactee_contactor_ids,
  contactor_ids
)

contactee_ids_missing_in_contactors


# IDs in contactors without contactee records

contactors_without_contactees <- setdiff(
  contactor_ids,
  contactee_contactor_ids
)

contactors_without_contactees


# Number of contactors without contactees

length(contactors_without_contactees)


# ============================================================
# STEP 6: CHECK CONTACTEE ID MISSING VALUES
# ============================================================

sum(
  is.na(contact_data_contactees_clean$contactor_id)
)


# ============================================================
# STEP 7: VALIDATE NUTRITION AND HOUSEHOLD IDs
# ============================================================

# Unique household IDs

household_ids <- unique(
  household_data_clean$id
)

# Unique nutrition household IDs

nutrition_household_ids <- unique(
  nutrition_data_clean$household_id
)

# Remove missing IDs for comparison

household_ids <- household_ids[
  !is.na(household_ids)
]

nutrition_household_ids <- nutrition_household_ids[
  !is.na(nutrition_household_ids)
]

# Nutrition household IDs not found in household dataset

nutrition_ids_missing_in_households <- setdiff(
  nutrition_household_ids,
  household_ids
)

nutrition_ids_missing_in_households


# Household IDs without nutrition records

households_without_nutrition <- setdiff(
  household_ids,
  nutrition_household_ids
)

length(households_without_nutrition)


# ============================================================
# STEP 8: CHECK DUPLICATE IDs
# ============================================================

# Participant contactor IDs

sum(
  duplicated(participant_data_clean$contactor_id)
)

# Contactor IDs

sum(
  duplicated(contact_data_contactors_clean$id)
)

# Household IDs

sum(
  duplicated(household_data_clean$id)
)

# Nutrition child IDs

sum(
  duplicated(nutrition_data_clean$id)
)


# ============================================================
# STEP 9: CHECK MISSING ID VALUES
# ============================================================

sum(is.na(participant_data_clean$contactor_id))

sum(is.na(contact_data_contactors_clean$id))

sum(is.na(contact_data_contactees_clean$contactor_id))

sum(is.na(household_data_clean$id))

sum(is.na(nutrition_data_clean$id))

sum(is.na(nutrition_data_clean$household_id))


# ============================================================
# STEP 10: CREATE VALIDATION SUMMARY
# ============================================================

validation_summary <- data.frame(
  
  Validation = c(
    "Participant records",
    "Unique participant contactor IDs",
    "Contactor records",
    "Unique contactor IDs",
    "Participant-contactor IDs match",
    "Contactee records",
    "Contactee IDs not found in contactors",
    "Contactors without contactee records",
    "Household records",
    "Nutrition records",
    "Nutrition household IDs not found in households"
  ),
  
  Result = c(
    
    nrow(participant_data_clean),
    
    n_distinct(
      participant_data_clean$contactor_id
    ),
    
    nrow(contact_data_contactors_clean),
    
    n_distinct(
      contact_data_contactors_clean$id
    ),
    
    participant_contactor_match,
    
    nrow(contact_data_contactees_clean),
    
    length(
      contactee_ids_missing_in_contactors
    ),
    
    length(
      contactors_without_contactees
    ),
    
    nrow(household_data_clean),
    
    nrow(nutrition_data_clean),
    
    length(
      nutrition_ids_missing_in_households
    )
    
  )
  
)

validation_summary


# ============================================================
# STEP 11: SAVE VALIDATION SUMMARY
# ============================================================

validation_file <-
  "04_Results_Tables/07_Data_Validation_Summary.csv"

if (!file.exists(validation_file)) {
  
  write.csv(
    validation_summary,
    validation_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing validation summary preserved."
  )
  
}


# ============================================================
# STEP 12: SAVE ID MISMATCH DETAILS
# ============================================================

id_validation_details <- list(
  
  participant_ids_missing_in_contactors =
    participant_ids_missing_in_contactors,
  
  contactor_ids_missing_in_participants =
    contactor_ids_missing_in_participants,
  
  contactee_ids_missing_in_contactors =
    contactee_ids_missing_in_contactors,
  
  contactors_without_contactees =
    contactors_without_contactees,
  
  nutrition_ids_missing_in_households =
    nutrition_ids_missing_in_households
  
)

saveRDS(
  id_validation_details,
  "04_Results_Tables/08_ID_Validation_Details.RDS"
)


# ============================================================
# STEP 13: FINAL VALIDATION CHECK
# ============================================================

validation_summary

participant_contactor_match

length(contactee_ids_missing_in_contactors)

length(contactors_without_contactees)

length(nutrition_ids_missing_in_households)

# CHECK NUTRITION RECORDS WITH MISSING HOUSEHOLD ID

nutrition_data_clean %>%
  filter(is.na(household_id)) %>%
  select(id, household_id, participant_consent,
         participant_sex, participant_age_days)
length(household_ids)

length(nutrition_household_ids)

length(households_without_nutrition)
# ============================================================
# END OF FILE 06
# ============================================================
