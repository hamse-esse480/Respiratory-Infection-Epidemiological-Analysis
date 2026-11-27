
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 07:
# DESCRIPTIVE ANALYSIS OF PARTICIPANTS
# ============================================================


# ============================================================
# STEP 1: SET WORKING DIRECTORY
# ============================================================

setwd("D:/MASTER EPIDIMIOLOGY COURSES/Data Analys courses/R APP LESSONS/R Project one/R_Project_01")


# ============================================================
# STEP 2: LOAD REQUIRED PACKAGE
# ============================================================

library(dplyr)


# ============================================================
# STEP 3: LOAD CLEANED PARTICIPANT DATA
# ============================================================

participant_data_clean <- readRDS(
  "03_Clean_Data/participant_data_clean.RDS"
)


# Check dataset dimensions

dim(participant_data_clean)


# Check variable names

names(participant_data_clean)


# Check structure

str(participant_data_clean)


# ============================================================
# STEP 4: PARTICIPANT SEX
# ============================================================

participant_sex_table <- participant_data_clean %>%
  count(participant_sex, name = "Frequency") %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100, 1
    )
  )

print(participant_sex_table)


# ============================================================
# STEP 5: PARTICIPANT AGE GROUP
# ============================================================

participant_age_table <- participant_data_clean %>%
  count(participant_age_group_sample, name = "Frequency") %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100, 1
    )
  )

print(participant_age_table)


# ============================================================
# STEP 6: PARTICIPANT OCCUPATION
# ============================================================

participant_occupation_table <- participant_data_clean %>%
  count(occupation, name = "Frequency") %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100, 1
    )
  ) %>%
  arrange(desc(Frequency))

print(participant_occupation_table)


# ============================================================
# STEP 7: PNEUMONIA STATUS
# ============================================================

pneumonia_table <- participant_data_clean %>%
  mutate(
    pneumonia_status = case_when(
      pneumonia == TRUE ~ "Yes",
      pneumonia == FALSE ~ "No",
      is.na(pneumonia) ~ NA_character_
    )
  ) %>%
  count(pneumonia_status, name = "Frequency") %>%
  mutate(
    Percentage = round(
      Frequency / sum(Frequency) * 100, 1
    )
  )

print(pneumonia_table)


# ============================================================
# STEP 8: HOUSEHOLD SIZE SUMMARY
# ============================================================

household_size_summary <- participant_data_clean %>%
  summarise(
    Total_participants = n(),
    Non_missing = sum(!is.na(household_size)),
    Missing = sum(is.na(household_size)),
    Mean = round(mean(household_size, na.rm = TRUE), 2),
    SD = round(sd(household_size, na.rm = TRUE), 2),
    Median = round(median(household_size, na.rm = TRUE), 2),
    Q1 = round(
      quantile(household_size, 0.25, na.rm = TRUE), 2
    ),
    Q3 = round(
      quantile(household_size, 0.75, na.rm = TRUE), 2
    ),
    Minimum = min(household_size, na.rm = TRUE),
    Maximum = max(household_size, na.rm = TRUE)
  )

print(household_size_summary)


# ============================================================
# STEP 9: SAVE RESULTS WITHOUT OVERWRITING OLD FILES
# ============================================================

save_if_new <- function(data, filename) {
  
  file_path <- file.path(
    "04_Results_Tables",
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
    
    message(
      "Existing file preserved: ",
      filename
    )
  }
}


# Save participant sex

save_if_new(
  participant_sex_table,
  "09_Participant_Sex_Descriptive.csv"
)


# Save participant age group

save_if_new(
  participant_age_table,
  "10_Participant_Age_Group_Descriptive.csv"
)


# Save participant occupation

save_if_new(
  participant_occupation_table,
  "11_Participant_Occupation_Descriptive.csv"
)


# Save pneumonia status

save_if_new(
  pneumonia_table,
  "12_Pneumonia_Status_Descriptive.csv"
)


# Save household size summary

save_if_new(
  household_size_summary,
  "13_Household_Size_Descriptive.csv"
)


# ============================================================
# STEP 10: FINAL CHECK
# ============================================================

cat("\n")
cat("============================================\n")
cat("PARTICIPANT DESCRIPTIVE ANALYSIS COMPLETED\n")
cat("============================================\n")

cat("Total participants:",
    nrow(participant_data_clean), "\n")

cat("Participant sex table: Completed\n")
cat("Participant age group table: Completed\n")
cat("Participant occupation table: Completed\n")
cat("Pneumonia status table: Completed\n")
cat("Household size summary: Completed\n")

cat("============================================\n")
