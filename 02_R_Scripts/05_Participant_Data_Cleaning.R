
# FILE 05: PARTICIPANT DATA CLEANING
# ============================================================


# ============================================================
# STEP 1: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)


# ============================================================
# STEP 2: LOAD ORIGINAL PARTICIPANT DATA
# ============================================================

if (!exists("participant_data")) {
  
  participant_data <- readRDS(
    "01_Data/participant_data.RDS"
  )
  
}


# ============================================================
# STEP 3: CHECK ORIGINAL DATASET
# ============================================================

# Dataset dimensions

dim(participant_data)

# Variable names

names(participant_data)

# Dataset structure

str(participant_data)

# First six observations

head(participant_data)

# Last six observations

tail(participant_data)


# ============================================================
# STEP 4: CREATE A COPY FOR CLEANING
# ============================================================

participant_data_clean <- participant_data


# ============================================================
# STEP 5: CHECK PARTICIPANT ID
# ============================================================

# Total records

nrow(participant_data_clean)

# Unique participant IDs

n_distinct(
  participant_data_clean$contactor_id
)

# Missing IDs

sum(
  is.na(participant_data_clean$contactor_id)
)

# Duplicate IDs

sum(
  duplicated(participant_data_clean$contactor_id)
)

# Display duplicated IDs

participant_data_clean %>%
  count(contactor_id) %>%
  filter(n > 1)


# ============================================================
# STEP 6: CHECK PARTICIPANT CONSENT
# ============================================================

table(
  participant_data_clean$participant_consent,
  useNA = "ifany"
)


# ============================================================
# STEP 7: CHECK PARTICIPANT SEX
# ============================================================

table(
  participant_data_clean$participant_sex,
  useNA = "ifany"
)


# ============================================================
# STEP 8: CHECK PARTICIPANT AGE GROUP VARIABLES
# ============================================================

# Age group 80

table(
  participant_data_clean$participant_age_group_80,
  useNA = "ifany"
)

# Age group 60

table(
  participant_data_clean$participant_age_group_60,
  useNA = "ifany"
)

# Age group sample

table(
  participant_data_clean$participant_age_group_sample,
  useNA = "ifany"
)


# ============================================================
# STEP 9: CHECK SAMPLE TYPE
# ============================================================

table(
  participant_data_clean$stype,
  useNA = "ifany"
)


# ============================================================
# STEP 10: CHECK OCCUPATION
# ============================================================

table(
  participant_data_clean$occupation,
  useNA = "ifany"
)


# ============================================================
# STEP 11: CHECK HOUSEHOLD SIZE
# ============================================================

summary(
  participant_data_clean$household_size
)

# Household size descriptive statistics

household_size_summary <- data.frame(
  
  Total = sum(
    !is.na(participant_data_clean$household_size)
  ),
  
  Minimum = min(
    participant_data_clean$household_size,
    na.rm = TRUE
  ),
  
  Maximum = max(
    participant_data_clean$household_size,
    na.rm = TRUE
  ),
  
  Mean = mean(
    participant_data_clean$household_size,
    na.rm = TRUE
  ),
  
  Median = median(
    participant_data_clean$household_size,
    na.rm = TRUE
  ),
  
  SD = sd(
    participant_data_clean$household_size,
    na.rm = TRUE
  )
  
)

household_size_summary


# ============================================================
# STEP 12: CHECK TRAVEL DISTANCE VARIABLES
# ============================================================

# Travel 0-5 km

table(
  participant_data_clean$travel_0_5km,
  useNA = "ifany"
)

# Travel 5-10 km

table(
  participant_data_clean$travel_5_10km,
  useNA = "ifany"
)

# Travel 10-50 km

table(
  participant_data_clean$travel_10_50km,
  useNA = "ifany"
)

# Travel 50 km or greater

table(
  participant_data_clean$travel_50km_gt,
  useNA = "ifany"
)


# ============================================================
# STEP 13: CHECK TRAVEL STAY VARIABLES
# ============================================================

# Stay after travel 0-5 km

table(
  participant_data_clean$travel_0_5km_stay,
  useNA = "ifany"
)

# Stay after travel 5-10 km

table(
  participant_data_clean$travel_5_10km_stay,
  useNA = "ifany"
)

# Stay after travel 10-50 km

table(
  participant_data_clean$travel_10_50km_stay,
  useNA = "ifany"
)

# Stay after travel 50 km or greater

table(
  participant_data_clean$travel_50km_gt_stay,
  useNA = "ifany"
)


# ============================================================
# STEP 14: CHECK PNEUMONIA STATUS
# ============================================================

table(
  participant_data_clean$pneumonia,
  useNA = "ifany"
)


# ============================================================
# STEP 15: CHECK PNEUMONIA TIME
# ============================================================

table(
  participant_data_clean$morbidities_pneumonia_time,
  useNA = "ifany"
)


# ============================================================
# STEP 16: CHECK MISSING VALUES
# ============================================================

# Missing values in each variable

colSums(
  is.na(participant_data_clean)
)

# Total missing values

sum(
  is.na(participant_data_clean)
)


# ============================================================
# STEP 17: CHECK EMPTY CHARACTER VALUES
# ============================================================

empty_values <- sapply(
  participant_data_clean,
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
# STEP 18: REPLACE EMPTY STRINGS WITH NA
# ============================================================

# Preserve original dataset
# Replace only empty character values

for (i in names(participant_data_clean)) {
  
  if (is.character(participant_data_clean[[i]])) {
    
    participant_data_clean[[i]][
      participant_data_clean[[i]] == ""
    ] <- NA
    
  }
  
}


# ============================================================
# STEP 19: CHECK HOUSEHOLD SIZE RANGE
# ============================================================

range(
  participant_data_clean$household_size,
  na.rm = TRUE
)


# ============================================================
# STEP 20: CHECK PNEUMONIA DISTRIBUTION
# ============================================================

# Frequency

table(
  participant_data_clean$pneumonia,
  useNA = "ifany"
)

# Pneumonia status by sex

table(
  participant_data_clean$participant_sex,
  participant_data_clean$pneumonia,
  useNA = "ifany"
)


# ============================================================
# STEP 21: CHECK DATASET AFTER CLEANING
# ============================================================

# Dimensions

dim(participant_data_clean)

# Variable names

names(participant_data_clean)

# Structure

str(participant_data_clean)

# Missing values

colSums(
  is.na(participant_data_clean)
)


# ============================================================
# STEP 22: CREATE PARTICIPANT MISSINGNESS TABLE
# ============================================================

participant_missingness <- data.frame(
  
  Variable = names(participant_data_clean),
  
  Missing = colSums(
    is.na(participant_data_clean)
  ),
  
  Percentage = round(
    colSums(is.na(participant_data_clean)) /
      nrow(participant_data_clean) * 100,
    2
  )
  
)

participant_missingness


# ============================================================
# STEP 23: SAVE PARTICIPANT MISSINGNESS TABLE
# ============================================================

missingness_file <-
  "04_Results_Tables/05_Participant_Missingness.csv"

if (!file.exists(missingness_file)) {
  
  write.csv(
    participant_missingness,
    missingness_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing participant missingness table preserved."
  )
  
}


# ============================================================
# STEP 24: SAVE HOUSEHOLD SIZE SUMMARY
# ============================================================

household_size_file <-
  "04_Results_Tables/06_Household_Size_Summary.csv"

if (!file.exists(household_size_file)) {
  
  write.csv(
    household_size_summary,
    household_size_file,
    row.names = FALSE
  )
  
} else {
  
  message(
    "Existing household size summary preserved."
  )
  
}


# ============================================================
# STEP 25: SAVE CLEANED PARTICIPANT DATASET
# ============================================================

saveRDS(
  participant_data_clean,
  "03_Clean_Data/participant_data_clean.RDS"
)


# ============================================================
# STEP 26: FINAL DATA CHECK
# ============================================================

# Total records

nrow(participant_data_clean)

# Total variables

ncol(participant_data_clean)

# Unique participants

n_distinct(
  participant_data_clean$contactor_id
)

# Missing values

colSums(
  is.na(participant_data_clean)
)

# First six records

head(participant_data_clean)


# ============================================================
# END OF FILE 05
# ============================================================
