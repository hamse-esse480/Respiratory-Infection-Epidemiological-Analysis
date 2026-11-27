
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 02: HOUSEHOLD DATA CLEANING
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)


# ============================================================
# STEP 2: LOAD ORIGINAL HOUSEHOLD DATA
# ============================================================

# Check whether original dataset is available

if (!exists("household_data")) {
  
  household_data <- readRDS(
    "01_Data/household_data.RDS"
  )
  
}


# ============================================================
# STEP 3: CHECK ORIGINAL DATASET
# ============================================================

# Dataset dimensions

dim(household_data)

# Variable names

names(household_data)

# Dataset structure

str(household_data)

# First six observations

head(household_data)

# Last six observations

tail(household_data)


# ============================================================
# STEP 4: CREATE A COPY FOR CLEANING
# ============================================================

household_data_clean <- household_data


# ============================================================
# STEP 5: CHECK DUPLICATE HOUSEHOLD IDs
# ============================================================

# Total records

nrow(household_data_clean)

# Number of unique household IDs

n_distinct(household_data_clean$id)

# Check duplicated IDs

sum(duplicated(household_data_clean$id))

# Display duplicated household IDs, if any

household_data_clean %>%
  count(id) %>%
  filter(n > 1)


# ============================================================
# STEP 6: CHECK MISSING VALUES
# ============================================================

# Missing values in each variable

colSums(is.na(household_data_clean))

# Total missing values

sum(is.na(household_data_clean))


# ============================================================
# STEP 7: CHECK EMPTY CHARACTER VALUES
# ============================================================

# Identify empty strings in character variables

empty_values <- sapply(
  household_data_clean,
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
# STEP 8: CONVERT EMPTY STRINGS TO MISSING VALUES
# ============================================================

# Replace empty strings with NA
# Original dataset remains unchanged

for (i in names(household_data_clean)) {
  
  if (is.character(household_data_clean[[i]])) {
    
    household_data_clean[[i]][
      household_data_clean[[i]] == ""
    ] <- NA
    
  }
  
}


# ============================================================
# STEP 9: CHECK HOUSEHOLD PRESENCE
# ============================================================

table(
  household_data_clean$household_present,
  useNA = "ifany"
)


# ============================================================
# STEP 10: CHECK HOUSEHOLD CONSENT
# ============================================================

table(
  household_data_clean$household_consent,
  useNA = "ifany"
)


# ============================================================
# STEP 11: CHECK HOUSEHOLD ROOM VARIABLES
# ============================================================

# Total rooms

summary(
  household_data_clean$rooms_total
)

# Sleeping rooms

summary(
  household_data_clean$rooms_sleep
)


# ============================================================
# STEP 12: CHECK WATER SOURCE
# ============================================================

table(
  household_data_clean$water_source,
  useNA = "ifany"
)


# ============================================================
# STEP 13: CHECK HOUSE LEAKAGE
# ============================================================

table(
  household_data_clean$house_leakage,
  useNA = "ifany"
)


# ============================================================
# STEP 14: CHECK HOUSE DRAFT
# ============================================================

table(
  household_data_clean$house_draft,
  useNA = "ifany"
)


# ============================================================
# STEP 15: CHECK HOUSEHOLD FUEL
# ============================================================

table(
  household_data_clean$house_fuel,
  useNA = "ifany"
)


# ============================================================
# STEP 16: CHECK HOUSE VENTILATION
# ============================================================

table(
  household_data_clean$house_ventilation,
  useNA = "ifany"
)


# ============================================================
# STEP 17: CHECK SETTLEMENT DURATION
# ============================================================

table(
  household_data_clean$house_settle,
  useNA = "ifany"
)


# ============================================================
# STEP 18: CHECK HOUSEHOLD SUBSTANCE USE
# ============================================================

table(
  household_data_clean$household_substance_use,
  useNA = "ifany"
)


# ============================================================
# STEP 19: CHECK HOUSEHOLD MEMBERS
# ============================================================

summary(
  household_data_clean$household_members
)


# ============================================================
# STEP 20: CHECK DATASET AFTER CLEANING
# ============================================================

# Dimensions

dim(household_data_clean)

# Variable names

names(household_data_clean)

# Structure

str(household_data_clean)

# Missing values

colSums(is.na(household_data_clean))


# ============================================================
# STEP 21: CREATE HOUSEHOLD MISSINGNESS TABLE
# ============================================================

household_missingness <- data.frame(
  
  Variable = names(household_data_clean),
  
  Missing = colSums(is.na(household_data_clean)),
  
  Percentage = round(
    colSums(is.na(household_data_clean)) /
      nrow(household_data_clean) * 100,
    2
  )
  
)

household_missingness


# ============================================================
# STEP 22: SAVE MISSINGNESS TABLE
# ============================================================

missingness_file <-
  "04_Results_Tables/02_Household_Missingness.csv"

if (!file.exists(missingness_file)) {
  
  write.csv(
    household_missingness,
    missingness_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing household missingness table preserved."
  )
  
}


# ============================================================
# STEP 23: SAVE CLEANED HOUSEHOLD DATASET
# ============================================================

saveRDS(
  household_data_clean,
  "03_Clean_Data/household_data_clean.RDS"
)


# ============================================================
# STEP 24: FINAL CHECK
# ============================================================

dim(household_data_clean)

head(household_data_clean)

colSums(is.na(household_data_clean))


# ============================================================
# END OF FILE 02
# ============================================================
