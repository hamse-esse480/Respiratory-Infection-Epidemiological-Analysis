
# ============================================================
# PROJECT:
# Comprehensive Epidemiological Analysis of Respiratory
# Infection Risk Factors, Social Contacts and Child Nutrition
# in Digaale IDP Camp, Somaliland
#
# FILE 08:
# DESCRIPTIVE ANALYSIS OF HOUSEHOLD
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
# STEP 3: LOAD CLEANED HOUSEHOLD DATA
# ============================================================

household_data_clean <- readRDS(
  "03_Clean_Data/household_data_clean.RDS"
)


# Check dimensions

dim(household_data_clean)


# Check variable names

names(household_data_clean)


# Check structure

str(household_data_clean)


# ============================================================
# STEP 4: CREATE A FUNCTION FOR CATEGORICAL TABLES
# ============================================================

make_category_table <- function(data, variable) {
  
  valid_data <- data %>%
    filter(!is.na(.data[[variable]]))
  
  result <- valid_data %>%
    transmute(
      Category = as.character(.data[[variable]])
    ) %>%
    count(Category, name = "Frequency") %>%
    mutate(
      Percentage = round(
        Frequency / sum(Frequency) * 100, 1
      )
    ) %>%
    arrange(desc(Frequency))
  
  return(result)
}


# ============================================================
# STEP 5: HOUSEHOLD PRESENCE
# ============================================================

household_presence_table <- make_category_table(
  household_data_clean,
  "household_present"
)

print(household_presence_table)


# ============================================================
# STEP 6: HOUSEHOLD CONSENT
# ============================================================

household_consent_table <- make_category_table(
  household_data_clean,
  "household_consent"
)

print(household_consent_table)


# ============================================================
# STEP 7: TOTAL NUMBER OF ROOMS
# ============================================================

rooms_total_summary <- household_data_clean %>%
  summarise(
    Variable = "Total rooms",
    Total = n(),
    Non_missing = sum(!is.na(rooms_total)),
    Missing = sum(is.na(rooms_total)),
    Mean = round(mean(rooms_total, na.rm = TRUE), 2),
    SD = round(sd(rooms_total, na.rm = TRUE), 2),
    Median = round(median(rooms_total, na.rm = TRUE), 2),
    Q1 = round(
      quantile(rooms_total, 0.25, na.rm = TRUE), 2
    ),
    Q3 = round(
      quantile(rooms_total, 0.75, na.rm = TRUE), 2
    ),
    Minimum = min(rooms_total, na.rm = TRUE),
    Maximum = max(rooms_total, na.rm = TRUE)
  )


# ============================================================
# STEP 8: NUMBER OF SLEEPING ROOMS
# ============================================================

rooms_sleep_summary <- household_data_clean %>%
  summarise(
    Variable = "Sleeping rooms",
    Total = n(),
    Non_missing = sum(!is.na(rooms_sleep)),
    Missing = sum(is.na(rooms_sleep)),
    Mean = round(mean(rooms_sleep, na.rm = TRUE), 2),
    SD = round(sd(rooms_sleep, na.rm = TRUE), 2),
    Median = round(median(rooms_sleep, na.rm = TRUE), 2),
    Q1 = round(
      quantile(rooms_sleep, 0.25, na.rm = TRUE), 2
    ),
    Q3 = round(
      quantile(rooms_sleep, 0.75, na.rm = TRUE), 2
    ),
    Minimum = min(rooms_sleep, na.rm = TRUE),
    Maximum = max(rooms_sleep, na.rm = TRUE)
  )


# Combine room summaries

room_summary_table <- bind_rows(
  rooms_total_summary,
  rooms_sleep_summary
)

print(room_summary_table)


# ============================================================
# STEP 9: WATER SOURCE
# ============================================================

water_source_table <- make_category_table(
  household_data_clean,
  "water_source"
)

print(water_source_table)


# ============================================================
# STEP 10: HOUSE LEAKAGE
# ============================================================

house_leakage_table <- make_category_table(
  household_data_clean,
  "house_leakage"
)

print(house_leakage_table)


# ============================================================
# STEP 11: HOUSE DRAFT
# ============================================================

house_draft_table <- make_category_table(
  household_data_clean,
  "house_draft"
)

print(house_draft_table)


# ============================================================
# STEP 12: HOUSEHOLD FUEL
# ============================================================

house_fuel_table <- make_category_table(
  household_data_clean,
  "house_fuel"
)

print(house_fuel_table)


# ============================================================
# STEP 13: HOUSE VENTILATION
# ============================================================

house_ventilation_table <- make_category_table(
  household_data_clean,
  "house_ventilation"
)

print(house_ventilation_table)


# ============================================================
# STEP 14: SETTLEMENT DURATION
# ============================================================

house_settle_table <- make_category_table(
  household_data_clean,
  "house_settle"
)

print(house_settle_table)


# ============================================================
# STEP 15: HOUSEHOLD SUBSTANCE USE
# ============================================================

household_substance_table <- make_category_table(
  household_data_clean,
  "household_substance_use"
)

print(household_substance_table)


# ============================================================
# STEP 16: HOUSEHOLD MISSINGNESS SUMMARY
# ============================================================

household_missingness_summary <- data.frame(
  Variable = names(household_data_clean),
  
  Total = nrow(household_data_clean),
  
  Non_missing = sapply(
    household_data_clean,
    function(x) sum(!is.na(x))
  ),
  
  Missing = sapply(
    household_data_clean,
    function(x) sum(is.na(x))
  )
)

household_missingness_summary <- household_missingness_summary %>%
  mutate(
    Missing_Percentage = round(
      Missing / Total * 100, 1
    )
  )

print(household_missingness_summary)


# ============================================================
# STEP 17: SAVE RESULTS WITHOUT OVERWRITING OLD FILES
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


# Save household presence

save_if_new(
  household_presence_table,
  "08_HH_01_Presence.csv"
)


# Save household consent

save_if_new(
  household_consent_table,
  "08_HH_02_Consent.csv"
)


# Save room summary

save_if_new(
  room_summary_table,
  "08_HH_03_Room_Summary.csv"
)


# Save water source

save_if_new(
  water_source_table,
  "08_HH_04_Water_Source.csv"
)


# Save house leakage

save_if_new(
  house_leakage_table,
  "08_HH_05_Leakage.csv"
)


# Save house draft

save_if_new(
  house_draft_table,
  "08_HH_06_Draft.csv"
)


# Save household fuel

save_if_new(
  house_fuel_table,
  "08_HH_07_Fuel.csv"
)


# Save house ventilation

save_if_new(
  house_ventilation_table,
  "08_HH_08_Ventilation.csv"
)


# Save settlement duration

save_if_new(
  house_settle_table,
  "08_HH_09_Settlement.csv"
)


# Save household substance use

save_if_new(
  household_substance_table,
  "08_HH_10_Substance_Use.csv"
)


# Save missingness summary

save_if_new(
  household_missingness_summary,
  "08_HH_11_Missingness_Summary.csv"
)


# ============================================================
# STEP 18: FINAL CHECK
# ============================================================

cat("\n")
cat("============================================\n")
cat("HOUSEHOLD DESCRIPTIVE ANALYSIS COMPLETED\n")
cat("============================================\n")

cat("Total household records:",
    nrow(household_data_clean), "\n")

cat("Household presence: Completed\n")
cat("Household consent: Completed\n")
cat("Room summary: Completed\n")
cat("Water source: Completed\n")
cat("House leakage: Completed\n")
cat("House draft: Completed\n")
cat("Household fuel: Completed\n")
cat("House ventilation: Completed\n")
cat("Settlement duration: Completed\n")
cat("Household substance use: Completed\n")
cat("Missingness summary: Completed\n")

cat("============================================\n")



# ============================================================
# ADDITIONAL STEP: HOUSEHOLD MEMBERS SUMMARY
# ============================================================

household_members_summary <- household_data_clean %>%
  summarise(
    Total = n(),
    Non_missing = sum(!is.na(household_members)),
    Missing = sum(is.na(household_members)),
    Mean = round(mean(household_members, na.rm = TRUE), 2),
    SD = round(sd(household_members, na.rm = TRUE), 2),
    Median = round(median(household_members, na.rm = TRUE), 2),
    Q1 = round(
      quantile(household_members, 0.25, na.rm = TRUE), 2
    ),
    Q3 = round(
      quantile(household_members, 0.75, na.rm = TRUE), 2
    ),
    Minimum = min(household_members, na.rm = TRUE),
    Maximum = max(household_members, na.rm = TRUE)
  )

print(household_members_summary)


# Save without overwriting existing files

save_if_new(
  household_members_summary,
  "08_HH_12_Household_Members_Summary.csv"
)

