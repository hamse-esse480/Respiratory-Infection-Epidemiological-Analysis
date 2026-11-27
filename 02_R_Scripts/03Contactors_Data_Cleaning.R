
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 03: CONTACTORS DATA CLEANING
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)


# ============================================================
# STEP 2: LOAD ORIGINAL CONTACTORS DATA
# ============================================================

if (!exists("contact_data_contactors")) {
  
  contact_data_contactors <- readRDS(
    "01_Data/contact_data_contactors.RDS"
  )
  
}


# ============================================================
# STEP 3: CHECK ORIGINAL DATASET
# ============================================================

# Dataset dimensions

dim(contact_data_contactors)

# Variable names

names(contact_data_contactors)

# Dataset structure

str(contact_data_contactors)

# First six observations

head(contact_data_contactors)

# Last six observations

tail(contact_data_contactors)


# ============================================================
# STEP 4: CREATE A COPY FOR CLEANING
# ============================================================

contact_data_contactors_clean <-
  contact_data_contactors


# ============================================================
# STEP 5: CHECK CONTACTOR ID
# ============================================================

# Total records

nrow(contact_data_contactors_clean)

# Unique IDs

n_distinct(contact_data_contactors_clean$id)

# Missing IDs

sum(is.na(contact_data_contactors_clean$id))

# Duplicate IDs

sum(duplicated(contact_data_contactors_clean$id))

# Display duplicated IDs

contact_data_contactors_clean %>%
  count(id) %>%
  filter(n > 1)


# ============================================================
# STEP 6: CHECK MISSING VALUES
# ============================================================

colSums(is.na(contact_data_contactors_clean))

sum(is.na(contact_data_contactors_clean))


# ============================================================
# STEP 7: CHECK EMPTY CHARACTER VALUES
# ============================================================

empty_values <- sapply(
  contact_data_contactors_clean,
  function(x) {
    
    if (is.character(x)) {
      
      sum(x == "", na.rm = TRUE)
      
    } else {
      
      0
      
    }
    
  }
)

empty_values


# ============================================================
# STEP 8: REPLACE EMPTY STRINGS WITH NA
# ============================================================

for (i in names(contact_data_contactors_clean)) {
  
  if (is.character(contact_data_contactors_clean[[i]])) {
    
    contact_data_contactors_clean[[i]][
      contact_data_contactors_clean[[i]] == ""
    ] <- NA
    
  }
  
}


# ============================================================
# STEP 9: CHECK CONTACTOR SEX
# ============================================================

table(
  contact_data_contactors_clean$sex,
  useNA = "ifany"
)


# ============================================================
# STEP 10: CHECK CONTACT DAY
# ============================================================

table(
  contact_data_contactors_clean$contacts_day,
  useNA = "ifany"
)


# ============================================================
# STEP 11: CHECK ESTIMATED INDIRECT CONTACTS
# ============================================================

table(
  contact_data_contactors_clean$contacts_other_est,
  useNA = "ifany"
)


# ============================================================
# STEP 12: CHECK PARTICIPANT AGE
# ============================================================

summary(
  contact_data_contactors_clean$participant_age_years
)


# ============================================================
# STEP 13: CHECK TOTAL DIRECT CONTACTS
# ============================================================

summary(
  contact_data_contactors_clean$contacts_total
)


# ============================================================
# STEP 14: CHECK CONTACT DATE
# ============================================================

summary(
  contact_data_contactors_clean$contacts_date
)


# ============================================================
# STEP 15: CHECK SAMPLE WEIGHT
# ============================================================

summary(
  contact_data_contactors_clean$pw
)


# ============================================================
# STEP 16: CHECK NUMERIC VARIABLE RANGES
# ============================================================

# Participant age

range(
  contact_data_contactors_clean$participant_age_years,
  na.rm = TRUE
)

# Total direct contacts

range(
  contact_data_contactors_clean$contacts_total,
  na.rm = TRUE
)

# Sample weight

range(
  contact_data_contactors_clean$pw,
  na.rm = TRUE
)


# ============================================================
# STEP 17: CHECK DATASET AFTER CLEANING
# ============================================================

dim(contact_data_contactors_clean)

str(contact_data_contactors_clean)

colSums(is.na(contact_data_contactors_clean))


# ============================================================
# STEP 18: CREATE MISSINGNESS TABLE
# ============================================================

contactors_missingness <- data.frame(
  
  Variable = names(contact_data_contactors_clean),
  
  Missing = colSums(
    is.na(contact_data_contactors_clean)
  ),
  
  Percentage = round(
    colSums(is.na(contact_data_contactors_clean)) /
      nrow(contact_data_contactors_clean) * 100,
    2
  )
  
)

contactors_missingness


# ============================================================
# STEP 19: SAVE MISSINGNESS TABLE
# ============================================================

missingness_file <-
  "04_Results_Tables/03_Contactors_Missingness.csv"

if (!file.exists(missingness_file)) {
  
  write.csv(
    contactors_missingness,
    missingness_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing contactors missingness table preserved."
  )
  
}


# ============================================================
# STEP 20: SAVE CLEANED CONTACTORS DATASET
# ============================================================

saveRDS(
  contact_data_contactors_clean,
  "03_Clean_Data/contact_data_contactors_clean.RDS"
)


# ============================================================
# STEP 21: FINAL CHECK
# ============================================================

dim(contact_data_contactors_clean)

head(contact_data_contactors_clean)

colSums(is.na(contact_data_contactors_clean))


# ============================================================
# END OF FILE 03
# ============================================================
