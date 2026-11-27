
# ============================================================
# FILE 14: EPIDEMIOLOGICAL FIGURES AND VISUALIZATIONS
# PROJECT: DIGAALE IDP CAMP, SOMALILAND
# ============================================================

library(dplyr)
library(ggplot2)

# ============================================================
# STEP 1: SET DIRECTORIES
# ============================================================

clean_dir <- "03_Clean_Data"
figure_dir <- "05_Figures"

if (!dir.exists(figure_dir)) {
  dir.create(figure_dir, recursive = TRUE)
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

# Common figure theme

theme_epi <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      hjust = 0.5
    ),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

# ============================================================
# FIGURE 1: PNEUMONIA STATUS
# ============================================================

pneumonia_plot_data <- participant_data_clean %>%
  filter(!is.na(pneumonia)) %>%
  count(pneumonia) %>%
  mutate(
    Status = ifelse(pneumonia, "Pneumonia", "No pneumonia"),
    Percentage = n / sum(n) * 100
  )

figure_01 <- ggplot(
  pneumonia_plot_data,
  aes(x = Status, y = Percentage, fill = Status)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "Recorded Pneumonia Status",
    x = "Pneumonia status",
    y = "Percentage (%)"
  ) +
  theme_epi +
  theme(legend.position = "none")

ggsave(
  file.path(figure_dir, "14_01_Pneumonia_Status.png"),
  figure_01,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 2: PNEUMONIA BY SEX
# ============================================================

sex_plot_data <- participant_data_clean %>%
  filter(!is.na(pneumonia), !is.na(participant_sex)) %>%
  count(participant_sex, pneumonia) %>%
  group_by(participant_sex) %>%
  mutate(Percentage = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(
    Pneumonia_Status = ifelse(
      pneumonia, "Pneumonia", "No pneumonia"
    )
  )

figure_02 <- ggplot(
  sex_plot_data,
  aes(
    x = participant_sex,
    y = Percentage,
    fill = Pneumonia_Status
  )
) +
  geom_col(position = "stack") +
  labs(
    title = "Pneumonia Status by Sex",
    x = "Sex",
    y = "Percentage (%)",
    fill = "Pneumonia status"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_02_Pneumonia_by_Sex.png"),
  figure_02,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 3: PNEUMONIA BY AGE GROUP
# ============================================================

age_plot_data <- participant_data_clean %>%
  filter(
    !is.na(pneumonia),
    !is.na(participant_age_group_sample)
  ) %>%
  count(participant_age_group_sample, pneumonia) %>%
  group_by(participant_age_group_sample) %>%
  mutate(Percentage = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(
    Pneumonia_Status = ifelse(
      pneumonia, "Pneumonia", "No pneumonia"
    )
  )

figure_03 <- ggplot(
  age_plot_data,
  aes(
    x = participant_age_group_sample,
    y = Percentage,
    fill = Pneumonia_Status
  )
) +
  geom_col() +
  labs(
    title = "Pneumonia Status by Age Group",
    x = "Age group",
    y = "Percentage (%)",
    fill = "Pneumonia status"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_03_Pneumonia_by_Age_Group.png"),
  figure_03,
  width = 10,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 4: PARTICIPANT AGE DISTRIBUTION
# ============================================================

age_distribution <- participant_data_clean %>%
  filter(!is.na(participant_age_group_sample)) %>%
  count(participant_age_group_sample)

figure_04 <- ggplot(
  age_distribution,
  aes(
    x = participant_age_group_sample,
    y = n
  )
) +
  geom_col() +
  geom_text(
    aes(label = n),
    vjust = -0.4,
    size = 4
  ) +
  labs(
    title = "Participant Distribution by Age Group",
    x = "Age group",
    y = "Number of participants"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_04_Participant_Age_Distribution.png"),
  figure_04,
  width = 10,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 5: SOCIAL CONTACT TYPE
# ============================================================

contact_type_data <- contact_data_contactees_clean %>%
  filter(!is.na(contact_type)) %>%
  count(contact_type) %>%
  mutate(
    Percentage = n / sum(n) * 100
  )

figure_05 <- ggplot(
  contact_type_data,
  aes(x = contact_type, y = Percentage)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "Distribution of Social Contact Types",
    x = "Contact type",
    y = "Percentage (%)"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_05_Social_Contact_Types.png"),
  figure_05,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================
# STEP 6: CONTACTEE AGE DISTRIBUTION
# ============================================

library(dplyr)
library(ggplot2)

# 1. Create age groups using the correct variable

contactee_age_data <- contact_data_contactees_clean %>%
  mutate(
    contact_age_group = case_when(
      is.na(contact_age) ~ NA_character_,
      contact_age < 2 ~ "<2",
      contact_age < 6 ~ "2-5",
      contact_age < 15 ~ "6-14",
      contact_age < 30 ~ "15-29",
      contact_age < 50 ~ "30-49",
      contact_age >= 50 ~ "50+"
    )
  ) %>%
  filter(!is.na(contact_age_group)) %>%
  count(contact_age_group) %>%
  mutate(
    contact_age_group = factor(
      contact_age_group,
      levels = c("<2", "2-5", "6-14", "15-29", "30-49", "50+")
    ),
    Percentage = round(n / sum(n) * 100, 1)
  )

# 2. Create figure

figure_06 <- ggplot(
  contactee_age_data,
  aes(x = contact_age_group, y = n)
) +
  geom_col() +
  geom_text(
    aes(label = n),
    vjust = -0.4,
    size = 4
  ) +
  labs(
    title = "Age Distribution of Social Contacts",
    x = "Age Group (Years)",
    y = "Number of Contacts"
  ) +
  theme_epi

# 3. Save figure

ggsave(
  file.path(figure_dir, "14_06_Contactee_Age_Distribution.png"),
  plot = figure_06,
  width = 10,
  height = 7,
  dpi = 300
)

# 4. Display results

print(contactee_age_data)
print(figure_06)
# ============================================================
# FIGURE 7: HOUSEHOLD WATER SOURCE
# ============================================================

water_data <- household_data_clean %>%
  filter(
    household_present == "yes",
    household_consent == "yes",
    !is.na(water_source)
  ) %>%
  count(water_source)

figure_07 <- ggplot(
  water_data,
  aes(
    x = reorder(water_source, n),
    y = n
  )
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Household Water Sources",
    x = "Water source",
    y = "Number of households"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_07_Household_Water_Source.png"),
  figure_07,
  width = 9,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 8: HOUSEHOLD LEAKAGE
# ============================================================

leakage_data <- household_data_clean %>%
  filter(
    household_present == "yes",
    household_consent == "yes",
    !is.na(house_leakage)
  ) %>%
  count(house_leakage) %>%
  mutate(
    Percentage = n / sum(n) * 100
  )

figure_08 <- ggplot(
  leakage_data,
  aes(x = house_leakage, y = Percentage)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(Percentage, 1), "%")),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "Household Roof Leakage",
    x = "Roof leakage",
    y = "Percentage (%)"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_08_Household_Leakage.png"),
  figure_08,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# FIGURE 9: CHILD MUAC DISTRIBUTION
# ============================================================

nutrition_analysis <- nutrition_data_clean %>%
  filter(
    participant_consent == "yes",
    !is.na(participant_age_days),
    participant_age_days >= 6 * 30.4375,
    participant_age_days < 60 * 30.4375,
    !is.na(muac)
  )

figure_09 <- ggplot(
  nutrition_analysis,
  aes(x = muac)
) +
  geom_histogram(
    bins = 15
  ) +
  labs(
    title = "MUAC Distribution among Children 6–59 Months",
    x = "MUAC (cm)",
    y = "Number of children"
  ) +
  theme_epi

ggsave(
  file.path(figure_dir, "14_09_Child_MUAC_Distribution.png"),
  figure_09,
  width = 8,
  height = 6,
  dpi = 300
)

# ============================================================
# STEP 10: VERIFY SAVED FIGURES
# ============================================================

figure_files <- list.files(
  figure_dir,
  pattern = "\\.png$",
  full.names = TRUE
)

figure_check <- data.frame(
  File = basename(figure_files),
  Size_KB = round(
    file.info(figure_files)$size / 1024,
    2
  ),
  Saved = file.exists(figure_files)
)

print(figure_check)

write.csv(
  figure_check,
  file.path(
    results_dir,
    "14_10_Figure_Saved_Check.csv"
  ),
  row.names = FALSE
)

message("FILE 14: FIGURES COMPLETED.")
# ============================================
# STEP 10: VERIFY ALL SAVED FIGURES
# ============================================

figure_files <- list.files(
  figure_dir,
  pattern = "\\.png$",
  full.names = TRUE
)

figure_check <- data.frame(
  Figure = basename(figure_files),
  File_Size_KB = round(
    file.info(figure_files)$size / 1024, 2
  ),
  Saved = file.exists(figure_files)
)

print(figure_check)

cat("\nTotal PNG figures:", nrow(figure_check), "\n")

cat(
  "Total figure size (KB):",
  round(sum(file.info(figure_files)$size / 1024), 2),
  "\n"
)

write.csv(
  figure_check,
  file.path(figure_dir, "14_10_Figure_Saved_Check.csv"),
  row.names = FALSE
)

