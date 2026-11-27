
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 04: CHILD NUTRITION DATA CLEANING
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)


# ============================================================
# STEP 2: LOAD ORIGINAL NUTRITION DATA
# ============================================================

if (!exists("nutrition_data")) {
  
  nutrition_data <- readRDS(
    "01_Data/nutrition_data.RDS"
  )
  
}


# ============================================================
# STEP 3: CHECK ORIGINAL DATASET
# ============================================================

# Dataset dimensions

dim(nutrition_data)

# Variable names

names(nutrition_data)

# Dataset structure

str(nutrition_data)

# First six observations

head(nutrition_data)

# Last six observations

tail(nutrition_data)


# ============================================================
# STEP 4: CREATE A COPY FOR CLEANING
# ============================================================

nutrition_data_clean <- nutrition_data


# ============================================================
# STEP 5: CHECK CHILD ID
# ============================================================

# Total records

nrow(nutrition_data_clean)

# Unique child IDs

n_distinct(nutrition_data_clean$id)

# Missing IDs

sum(is.na(nutrition_data_clean$id))

# Duplicate IDs

sum(duplicated(nutrition_data_clean$id))

# Display duplicated IDs

nutrition_data_clean %>%
  count(id) %>%
  filter(n > 1)


# ============================================================
# STEP 6: CHECK HOUSEHOLD ID
# ============================================================

summary(
  nutrition_data_clean$household_id
)

sum(is.na(nutrition_data_clean$household_id))


# ============================================================
# STEP 7: CHECK PARTICIPANT CONSENT
# ============================================================

table(
  nutrition_data_clean$participant_consent,
  useNA = "ifany"
)


# ============================================================
# STEP 8: CHECK CHILD SEX
# ============================================================

table(
  nutrition_data_clean$participant_sex,
  useNA = "ifany"
)


# ============================================================
# STEP 9: CHECK CHILD AGE IN DAYS
# ============================================================

summary(
  nutrition_data_clean$participant_age_days
)

range(
  nutrition_data_clean$participant_age_days,
  na.rm = TRUE
)


# ============================================================
# STEP 10: CHECK WEIGHT
# ============================================================

summary(
  nutrition_data_clean$weight
)

range(
  nutrition_data_clean$weight,
  na.rm = TRUE
)


# ============================================================
# STEP 11: CHECK HEIGHT AND LENGTH
# ============================================================

summary(
  nutrition_data_clean$height
)

range(
  nutrition_data_clean$height,
  na.rm = TRUE
)


# ============================================================
# STEP 12: CHECK HEIGHT TYPE INFORMATION
# ============================================================

table(
  nutrition_data_clean$height_type,
  useNA = "ifany"
)


# ============================================================
# STEP 13: CHECK MUAC
# ============================================================

summary(
  nutrition_data_clean$muac
)

range(
  nutrition_data_clean$muac,
  na.rm = TRUE
)


# ============================================================
# STEP 14: CHECK OEDEMA
# ============================================================

table(
  nutrition_data_clean$oedema,
  useNA = "ifany"
)


# ============================================================
# STEP 15: CHECK MISSING VALUES
# ============================================================

colSums(is.na(nutrition_data_clean))

sum(is.na(nutrition_data_clean))


# ============================================================
# STEP 16: CHECK EMPTY CHARACTER VALUES
# ============================================================

empty_values <- sapply(
  nutrition_data_clean,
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
# STEP 17: REPLACE EMPTY STRINGS WITH NA
# ============================================================

for (i in names(nutrition_data_clean)) {
  
  if (is.character(nutrition_data_clean[[i]])) {
    
    nutrition_data_clean[[i]][
      nutrition_data_clean[[i]] == ""
    ] <- NA
    
  }
  
}


# ============================================================
# STEP 18: CHECK ANTHROPOMETRIC SCREENING RANGES
# ============================================================

# These are broad data-review limits.
# They are NOT WHO nutritional classification cutoffs.

anthropometric_range_review <- nutrition_data_clean %>%
  filter(
    (!is.na(weight) & (weight < 0 | weight > 30)) |
      (!is.na(height) & (height < 40 | height > 130)) |
      (!is.na(muac) & (muac < 8 | muac > 25))
  )

anthropometric_range_review


# ============================================================
# STEP 19: CHECK AGE GROUP
# ============================================================

nutrition_data_clean$age_group_check <- ifelse(
  
  is.na(nutrition_data_clean$participant_age_days),
  
  NA,
  
  ifelse(
    nutrition_data_clean$participant_age_days <
      (24 * 30.4375),
    
    "<24 months",
    
    "24 months or older"
  )
  
)


table(
  nutrition_data_clean$age_group_check,
  useNA = "ifany"
)


# ============================================================
# STEP 20: CREATE MISSINGNESS TABLE
# ============================================================

nutrition_missingness <- data.frame(
  
  Variable = names(nutrition_data_clean),
  
  Missing = colSums(
    is.na(nutrition_data_clean)
  ),
  
  Percentage = round(
    colSums(is.na(nutrition_data_clean)) /
      nrow(nutrition_data_clean) * 100,
    2
  )
  
)

nutrition_missingness


# ============================================================
# STEP 21: SAVE MISSINGNESS TABLE
# ============================================================

missingness_file <-
  "04_Results_Tables/04_Nutrition_Missingness.csv"

if (!file.exists(missingness_file)) {
  
  write.csv(
    nutrition_missingness,
    missingness_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing nutrition missingness table preserved."
  )
  
}


# ============================================================
# STEP 22: SAVE CLEANED NUTRITION DATASET
# ============================================================

saveRDS(
  nutrition_data_clean,
  "03_Clean_Data/nutrition_data_clean.RDS"
)


# ============================================================
# STEP 23: FINAL CHECK
# ============================================================

dim(nutrition_data_clean)

str(nutrition_data_clean)

colSums(is.na(nutrition_data_clean))


# ============================================================
# END OF FILE 04
# ============================================================
