# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 01: DATA IMPORT AND INVENTORY
# ============================================================


# ============================================================
# STEP 1: CHECK WORKING DIRECTORY
# ============================================================

getwd()


# ============================================================
# STEP 2: LOAD REQUIRED PACKAGES
# ============================================================

library(dplyr)
library(tidyr)
library(readxl)


# ============================================================
# STEP 3: CHECK PROJECT FOLDER STRUCTURE
# ============================================================

list.files()

list.files("01_Data")

list.files("02_R_Scripts")

list.files("03_Clean_Data")

list.files("04_Results_Tables")

list.files("05_Figures")

list.files("06_Report")


# ============================================================
# STEP 4: IMPORT ORIGINAL DATASETS
# ============================================================

# 4.1 Participant dataset

participant_data <- readRDS(
  "01_Data/participant_data.RDS"
)


# 4.2 Household dataset

household_data <- readRDS(
  "01_Data/household_data.RDS"
)


# 4.3 Contactors dataset

contact_data_contactors <- readRDS(
  "01_Data/contact_data_contactors.RDS"
)


# 4.4 Contactees dataset

contact_data_contactees <- readRDS(
  "01_Data/contact_data_contactees.RDS"
)


# 4.5 Child nutrition dataset

nutrition_data <- readRDS(
  "01_Data/nutrition_data.RDS"
)


# ============================================================
# STEP 5: CHECK DATASET DIMENSIONS
# ============================================================

dim(participant_data)

dim(household_data)

dim(contact_data_contactors)

dim(contact_data_contactees)

dim(nutrition_data)


# ============================================================
# STEP 6: CHECK VARIABLE NAMES
# ============================================================

names(participant_data)

names(household_data)

names(contact_data_contactors)

names(contact_data_contactees)

names(nutrition_data)


# ============================================================
# STEP 7: CHECK DATA STRUCTURE
# ============================================================

str(participant_data)

str(household_data)

str(contact_data_contactors)

str(contact_data_contactees)

str(nutrition_data)


# ============================================================
# STEP 8: CHECK FIRST SIX RECORDS
# ============================================================

head(participant_data)

head(household_data)

head(contact_data_contactors)

head(contact_data_contactees)

head(nutrition_data)


# ============================================================
# STEP 9: CHECK MISSING VALUES
# ============================================================

colSums(is.na(participant_data))

colSums(is.na(household_data))

colSums(is.na(contact_data_contactors))

colSums(is.na(contact_data_contactees))

colSums(is.na(nutrition_data))


# ============================================================
# STEP 10: CREATE DATASET INVENTORY
# ============================================================

dataset_inventory <- data.frame(
  
  Dataset = c(
    "Participant",
    "Household",
    "Contactors",
    "Contactees",
    "Child Nutrition"
  ),
  
  Rows = c(
    nrow(participant_data),
    nrow(household_data),
    nrow(contact_data_contactors),
    nrow(contact_data_contactees),
    nrow(nutrition_data)
  ),
  
  Columns = c(
    ncol(participant_data),
    ncol(household_data),
    ncol(contact_data_contactors),
    ncol(contact_data_contactees),
    ncol(nutrition_data)
  )
  
)


# Display dataset inventory

dataset_inventory


# ============================================================
# STEP 11: SAVE DATASET INVENTORY
# ============================================================

write.csv(
  dataset_inventory,
  "04_Results_Tables/01_Dataset_Inventory.csv",
  row.names = FALSE
)


# ============================================================
# STEP 12: SAVE ORIGINAL DATASETS IN ENVIRONMENT
# ============================================================

ls()


# ============================================================
# END OF FILE 01
# ============================================================