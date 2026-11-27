
# ============================================================
# FILE 17: FINAL EPIDEMIOLOGICAL REPORT PREPARATION
# Project: Digaale IDP Camp, Somaliland
# Output: Word Academic Report
# ============================================================

# ------------------------------------------------------------
# STEP 1: SET PROJECT DIRECTORY
# ------------------------------------------------------------

project_dir <- paste0(
  "D:/MASTER EPIDIMIOLOGY COURSES/",
  "Data Analys courses/R APP LESSONS/",
  "R Project one/R_Project_01"
)

setwd(project_dir)

# Required directories

dir.create("06_Report", showWarnings = FALSE)

# ------------------------------------------------------------
# STEP 2: CHECK AND LOAD REQUIRED PACKAGES
# ------------------------------------------------------------

required_packages <- c(
  "officer",
  "flextable"
)

for (pkg in required_packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    
    install.packages(pkg)
    
  }
  
}

library(officer)
library(flextable)

# ------------------------------------------------------------
# STEP 3: DEFINE OUTPUT FILE
# ------------------------------------------------------------
# ============================================
# FIX INVALID UTF-8 TEXT
# ============================================

options(encoding = "UTF-8")

clean_utf8 <- function(x) {
  
  if (is.factor(x)) {
    x <- as.character(x)
  }
  
  if (is.character(x)) {
    x <- iconv(
      x,
      from = "",
      to = "UTF-8",
      sub = ""
    )
    
    x[is.na(x)] <- ""
  }
  
  return(x)
}

# Clean character columns in report tables
clean_report_table <- function(data) {
  
  data[] <- lapply(data, clean_utf8)
  
  return(data)
}

cat("UTF-8 cleaning function is ready.\n")
report_file <- file.path(
  "06_Report",
  "17_Final_Epidemiological_Report.docx"
)

# ------------------------------------------------------------
# STEP 4: CREATE WORD DOCUMENT AND SET PAGE FORMAT
# ------------------------------------------------------------

doc <- read_docx()

# A4 portrait page with 1-inch margins

page_properties <- prop_section(
  page_size = page_size(
    orient = "portrait",
    width = 8.27,
    height = 11.69
  ),
  page_margins = page_mar(
    top = 1,
    bottom = 1,
    left = 1,
    right = 1
  )
)

doc <- body_set_default_section(
  doc,
  value = page_properties
)
# ------------------------------------------------------------
# STEP 5: CREATE FORMATTING FUNCTIONS
# ------------------------------------------------------------

add_title <- function(doc, text) {
  
  body_add_par(
    doc,
    text,
    style = "Title"
  )
  
}

add_heading <- function(doc, text, level = 1) {
  
  body_add_par(
    doc,
    text,
    style = paste0("heading ", level)
  )
  
}

add_paragraph <- function(doc, text) {
  
  body_add_fpar(
    doc,
    fpar(
      ftext(
        text,
        prop = fp_text(
          font.family = "Times New Roman",
          font.size = 12
        )
      ),
      fp_p = fp_par(
        text.align = "justify",
        line_spacing = 1.5
      )
    )
  )
  
}

add_table <- function(doc, filename, caption) {
  
  if (file.exists(filename)) {
    
    table_data <- read.csv(
      filename,
      check.names = FALSE
    )
    
    ft <- flextable(table_data)
    
    ft <- theme_booktabs(ft)
    
    ft <- font(
      ft,
      fontname = "Times New Roman",
      part = "all"
    )
    
    ft <- fontsize(
      ft,
      size = 9,
      part = "all"
    )
    
    ft <- autofit(ft)
    
    doc <- body_add_par(
      doc,
      caption,
      style = "heading 3"
    )
    
    doc <- body_add_flextable(
      doc,
      value = ft
    )
    
    doc <- body_add_par(doc, "")
    
  } else {
    
    message(
      "Table not found: ",
      filename
    )
    
  }
  
  doc
  
}

add_figure <- function(doc, filename, caption) {
  
  if (file.exists(filename)) {
    
    doc <- body_add_par(
      doc,
      caption,
      style = "heading 3"
    )
    
    doc <- body_add_img(
      doc,
      src = filename,
      width = 6.2,
      height = 3.8
    )
    
    doc <- body_add_par(doc, "")
    
  } else {
    
    message(
      "Figure not found: ",
      filename
    )
    
  }
  
  doc
  
}

# ============================================
# STEP 6: TITLE PAGE
# ============================================

doc <- body_add_fpar(
  doc,
  fpar(
    ftext(
      "COMPREHENSIVE EPIDEMIOLOGICAL ANALYSIS OF RESPIRATORY INFECTION RISK FACTORS, SOCIAL CONTACTS AND CHILD NUTRITION IN DIGAALE IDP CAMP, SOMALILAND",
      prop = fp_text(
        font.family = "Times New Roman",
        font.size = 18,
        bold = TRUE
      )
    ),
    fp_p = fp_par(
      text.align = "center"
    )
  )
)

doc <- body_add_par(doc, "")

doc <- body_add_par(
  doc,
  "FINAL EPIDEMIOLOGICAL ANALYSIS REPORT",
  style = "heading 1"
)

doc <- body_add_par(doc, "")
# ------------------------------------------------------------
# STEP 7: ABSTRACT
# ------------------------------------------------------------

doc <- add_heading(doc, "ABSTRACT", 1)

doc <- add_paragraph(
  doc,
  paste(
    "Background: Respiratory infections are an important",
    "public health concern in displaced populations.",
    "Social contacts, household environments and child",
    "nutritional status may be relevant epidemiological",
    "factors in understanding respiratory infection patterns."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Objective: To describe pneumonia occurrence,",
    "participant characteristics, social contact patterns,",
    "household characteristics and child nutritional",
    "indicators in the available Digaale IDP Camp datasets."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Methods: Descriptive statistics, cross-tabulations,",
    "chi-square tests, Cramer's V, Wilcoxon rank-sum tests",
    "and logistic regression were used where appropriate.",
    "The analysis was conducted using R."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Results: A total of 509 participants were included",
    "in the participant-level analysis. Pneumonia was",
    "recorded in 169 participants (33.2%). The contactee",
    "dataset included 4,731 records. Household descriptive",
    "analyses included 464 consenting households, while",
    "the child nutrition dataset included 170 children",
    "aged 6–59 months."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Conclusion: Pneumonia occurrence differed across",
    "participant age groups. Younger children had higher",
    "adjusted odds of recorded pneumonia than participants",
    "aged 15–29 years, while participants aged 50 years",
    "and above had lower adjusted odds. Household and",
    "nutrition findings are descriptive and cannot be",
    "linked to individual pneumonia outcomes."
  )
)

doc <- add_paragraph(
  doc,
  "Keywords: Pneumonia, respiratory infection, social contacts, IDP, child nutrition, Somaliland."
)

# ------------------------------------------------------------
# STEP 8: INTRODUCTION
# ------------------------------------------------------------

doc <- add_heading(doc, "1. INTRODUCTION", 1)

doc <- add_paragraph(
  doc,
  paste(
    "Respiratory infections are a major public health",
    "concern, particularly in settings where population",
    "displacement, household crowding and frequent social",
    "interactions may influence patterns of disease",
    "transmission. Internally displaced populations may",
    "experience environmental and social conditions that",
    "increase vulnerability to infectious diseases."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Social contact patterns are relevant to respiratory",
    "infection epidemiology because close and frequent",
    "interactions may create opportunities for pathogen",
    "transmission. Household conditions, including water",
    "sources, ventilation, housing leakage and cooking",
    "fuel, may also provide important contextual information."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Child nutritional indicators are important for",
    "describing the nutritional situation of young children.",
    "However, nutritional indicators should only be linked",
    "to respiratory infection outcomes when valid",
    "participant-level identifiers and compatible records",
    "are available."
  )
)

# ------------------------------------------------------------
# STEP 9: OBJECTIVES
# ------------------------------------------------------------

doc <- add_heading(doc, "2. OBJECTIVES", 1)

doc <- add_heading(doc, "2.1 General Objective", 2)

doc <- add_paragraph(
  doc,
  paste(
    "To conduct an epidemiological analysis of pneumonia",
    "status, participant characteristics, social contacts,",
    "household characteristics and child nutritional",
    "indicators in Digaale IDP Camp, Somaliland."
  )
)

doc <- add_heading(doc, "2.2 Specific Objectives", 2)

objectives <- c(
  "To describe the socio-demographic characteristics of study participants.",
  "To estimate the proportion of participants with recorded pneumonia.",
  "To examine the distribution of pneumonia by sex and age group.",
  "To describe social contact patterns and contact characteristics.",
  "To describe available household characteristics.",
  "To describe nutritional indicators among children aged 6–59 months.",
  "To assess selected associations with pneumonia using appropriate statistical methods."
)

for (item in objectives) {
  
  doc <- body_add_par(
    doc,
    paste0("• ", item)
  )
  
}

# ------------------------------------------------------------
# STEP 10: METHODS
# ------------------------------------------------------------

doc <- add_heading(doc, "3. METHODS", 1)

doc <- add_heading(doc, "3.1 Study Setting", 2)

doc <- add_paragraph(
  doc,
  paste(
    "The analysis used data collected from Digaale",
    "Internally Displaced Persons (IDP) Camp, Somaliland.",
    "Further details about the geographical location,",
    "study period and data collection procedures should",
    "be inserted from the original study documentation."
  )
)

doc <- add_heading(doc, "3.2 Study Design", 2)

doc <- add_paragraph(
  doc,
  paste(
    "A cross-sectional analysis was conducted using",
    "available participant, social contact, household",
    "and child nutrition datasets."
  )
)

doc <- add_heading(doc, "3.3 Study Population and Datasets", 2)

doc <- add_paragraph(
  doc,
  paste(
    "The participant dataset included 509 records.",
    "The social contactee dataset included 4,731 records.",
    "Household descriptive analyses were based on 464",
    "households with available consent and household",
    "information. The nutrition dataset included 170",
    "children aged 6–59 months."
  )
)

doc <- add_heading(doc, "3.4 Data Management", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Data import, cleaning, validation, integration and",
    "analysis were performed using R. Dataset integration",
    "was undertaken only where compatible identifiers",
    "were available. Participant-level pneumonia data",
    "were linked with contactor information using the",
    "contactor identifier."
  )
)

doc <- add_heading(doc, "3.5 Statistical Analysis", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Categorical variables were summarized using",
    "frequencies and percentages. Continuous variables",
    "were described using appropriate summary statistics.",
    "Chi-square tests were used to assess associations",
    "between categorical variables, with Cramer's V",
    "used to describe association strength. Wilcoxon",
    "rank-sum tests were used for selected continuous",
    "variables."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Binary logistic regression was used to examine",
    "associations with recorded pneumonia. Crude odds",
    "ratios were obtained from separate univariable",
    "models, while adjusted odds ratios were obtained",
    "from multivariable models. The final model included",
    "sex, age group, and total social contacts, with a",
    "quadratic term for centered total contacts after",
    "evidence of non-linearity was identified."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Statistical significance was assessed using a",
    "two-sided p-value of less than 0.05. Results are",
    "interpreted as associations and not as evidence",
    "of causation."
  )
)

doc <- add_heading(doc, "3.6 Ethical Considerations", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Ethical approval, informed consent procedures,",
    "data access authorization and confidentiality",
    "arrangements should be reported according to the",
    "original study documentation. These details must",
    "be verified and completed before submission."
  )
)

# ------------------------------------------------------------
# STEP 11: RESULTS
# ------------------------------------------------------------

doc <- add_heading(doc, "4. RESULTS", 1)

doc <- add_heading(doc, "4.1 Participant Characteristics", 2)

doc <- add_paragraph(
  doc,
  paste(
    "The participant dataset included 509 individuals.",
    "Females accounted for 66.2% (n=337), while males",
    "accounted for 33.8% (n=172). The largest age group",
    "was 2–5 years (23.4%), followed by participants",
    "aged 50 years and above (21.2%)."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_01_Final_Participant_Characteristics.csv",
  "Table 1. Final participant characteristics"
)

doc <- add_heading(doc, "4.2 Pneumonia Outcome", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Among 509 participants, 169 (33.2%) had recorded",
    "pneumonia, while 340 (66.8%) did not have recorded",
    "pneumonia."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_02_Final_Pneumonia_Outcome.csv",
  "Table 2. Distribution of recorded pneumonia"
)

doc <- add_figure(
  doc,
  "05_Figures/14_01_Pneumonia_Status.png",
  "Figure 1. Pneumonia status among participants"
)

doc <- add_heading(doc, "4.3 Pneumonia by Sex and Age Group", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Recorded pneumonia was more frequent among males",
    "(41.9%) than females (28.8%). The highest recorded",
    "proportions were observed among children younger",
    "than 2 years (52.0%) and those aged 2–5 years",
    "(52.1%). The lowest proportion was observed among",
    "participants aged 50 years and above (9.3%)."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_03_Pneumonia_by_Sex_and_Age.csv",
  "Table 3. Pneumonia distribution by sex and age group"
)

doc <- add_figure(
  doc,
  "05_Figures/14_02_Pneumonia_by_Sex.png",
  "Figure 2. Pneumonia distribution by sex"
)

doc <- add_figure(
  doc,
  "05_Figures/14_03_Pneumonia_by_Age_Group.png",
  "Figure 3. Pneumonia distribution by age group"
)

doc <- add_figure(
  doc,
  "05_Figures/14_04_Participant_Age_Distribution.png",
  "Figure 4. Participant age distribution"
)

doc <- add_heading(doc, "4.4 Social Contact Characteristics", 2)

doc <- add_paragraph(
  doc,
  paste(
    "The contactee dataset contained 4,731 records.",
    "Physical contacts accounted for 77.3% (n=3,657),",
    "while nonphysical contacts accounted for 22.7%",
    "(n=1,074). The mean total number of contacts",
    "reported by contactors was 9.53 (SD=3.59), with",
    "a median of 10."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_04_Social_Contactor_Characteristics.csv",
  "Table 4. Social contactor characteristics"
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_05_Social_Contact_Number_Summary.csv",
  "Table 5. Summary of social contact numbers"
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_06_Social_Contactee_Characteristics.csv",
  "Table 6. Social contactee characteristics"
)

doc <- add_figure(
  doc,
  "05_Figures/14_05_Social_Contact_Types.png",
  "Figure 5. Distribution of social contact types"
)

doc <- add_figure(
  doc,
  "05_Figures/14_06_Contactee_Age_Distribution.png",
  "Figure 6. Age distribution of contactees"
)

doc <- add_heading(doc, "4.5 Household Characteristics", 2)

doc <- add_paragraph(
  doc,
  paste(
    "Household descriptive analyses were based on 464",
    "households with available consent and household",
    "information. Tanker truck was the most frequently",
    "reported water source (98.3%). Household leakage",
    "was reported in 73.5%, while 72.8% reported",
    "household drafts."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_07_Final_Household_Characteristics.csv",
  "Table 7. Final household characteristics"
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_08_Household_Size_Summary.csv",
  "Table 8. Household size summary"
)

doc <- add_figure(
  doc,
  "05_Figures/14_07_Household_Water_Source.png",
  "Figure 7. Household water source"
)

doc <- add_figure(
  doc,
  "05_Figures/14_08_Household_Leakage.png",
  "Figure 8. Household leakage"
)

doc <- add_heading(doc, "4.6 Child Nutritional Characteristics", 2)

doc <- add_paragraph(
  doc,
  paste(
    "The nutrition dataset included 170 children aged",
    "6–59 months. Among 169 children with valid MUAC",
    "measurements, 163 (96.4%) were classified as",
    "normal and 6 (3.6%) as moderate. No severe MUAC",
    "classification was recorded in the available data."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/15_09_Final_Child_Nutrition.csv",
  "Table 9. Final child nutrition characteristics"
)

doc <- add_figure(
  doc,
  "05_Figures/14_09_Child_MUAC_Distribution.png",
  "Figure 9. MUAC classification among eligible children"
)

# ------------------------------------------------------------
# STEP 12: ASSOCIATION ANALYSIS
# ------------------------------------------------------------

doc <- add_heading(doc, "5. ASSOCIATION ANALYSIS", 1)

doc <- add_paragraph(
  doc,
  paste(
    "Chi-square analyses identified statistically",
    "significant associations between pneumonia status",
    "and sex (χ²=8.781, p=0.003), age group",
    "(χ²=62.582, p<0.001), and occupation",
    "(χ²=23.183, p=0.0075). The corresponding Cramer's",
    "V values were 0.131, 0.351 and 0.213, respectively."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "No statistically significant associations were",
    "identified between pneumonia status and the",
    "available travel-distance categories. The Wilcoxon",
    "rank-sum test indicated a difference in household",
    "size distributions between pneumonia groups",
    "(p<0.001), while the difference in total social",
    "contacts was not statistically significant",
    "(p=0.075). Household size was not retained in",
    "the final adjusted regression model because",
    "some values required further verification."
  )
)

# ------------------------------------------------------------
# STEP 13: FINAL QUADRATIC LOGISTIC REGRESSION
# ------------------------------------------------------------

doc <- add_heading(
  doc,
  "6. MULTIVARIABLE LOGISTIC REGRESSION",
  1
)

doc <- add_paragraph(
  doc,
  paste(
    "The final adjusted logistic regression model",
    "included participant sex, age group, centered",
    "total social contacts and the squared centered",
    "total contact term. The quadratic model showed",
    "better fit than the linear model (AIC 589.47",
    "versus 593.73; likelihood ratio test p=0.0123)."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Compared with participants aged 15–29 years,",
    "children younger than 2 years had higher adjusted",
    "odds of recorded pneumonia (AOR=2.261, 95% CI:",
    "1.095–4.667, p=0.027). Participants aged 2–5",
    "years also had higher adjusted odds (AOR=2.184,",
    "95% CI: 1.113–4.286, p=0.023)."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Participants aged 50 years and above had lower",
    "adjusted odds compared with those aged 15–29",
    "years (AOR=0.238, 95% CI: 0.101–0.563,",
    "p=0.001). Sex and the linear centered contact",
    "term were not statistically significant."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "The squared centered contact term was statistically",
    "significant (OR=0.985, 95% CI: 0.972–0.998,",
    "p=0.020), supporting a non-linear relationship",
    "between total social contacts and the log-odds",
    "of recorded pneumonia."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "The estimated turning point was approximately",
    "10.19 contacts. This is a model-derived value",
    "and should not be interpreted as a clinical",
    "threshold or causal cut-off."
  )
)

doc <- add_table(
  doc,
  "04_Results_Tables/16_01_Quadratic_Model_OR.csv",
  "Table 10. Adjusted odds ratios from the quadratic logistic regression model"
)

# ------------------------------------------------------------
# STEP 14: MODEL DIAGNOSTICS
# ------------------------------------------------------------

doc <- add_heading(doc, "7. MODEL DIAGNOSTICS", 1)

doc <- add_paragraph(
  doc,
  paste(
    "The quadratic logistic regression model converged",
    "successfully and included 509 observations.",
    "Generalized variance inflation factors adjusted",
    "for degrees of freedom were close to 1, indicating",
    "no evidence of important multicollinearity among",
    "the model predictors."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "The likelihood ratio test comparing the linear",
    "and quadratic contact terms supported inclusion",
    "of the quadratic term (p=0.0123). The quadratic",
    "model had a lower AIC than the linear model."
  )
)

# ------------------------------------------------------------
# STEP 15: DISCUSSION
# ------------------------------------------------------------

doc <- add_heading(doc, "8. DISCUSSION", 1)

doc <- add_paragraph(
  doc,
  paste(
    "This analysis identified differences in recorded",
    "pneumonia across age groups. Children younger",
    "than five years had higher adjusted odds of",
    "recorded pneumonia compared with participants",
    "aged 15–29 years. Participants aged 50 years",
    "and above had lower adjusted odds in the fitted",
    "model. These findings describe associations",
    "within the available study dataset."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "The analysis also described a high proportion",
    "of physical contacts and frequent daily or almost",
    "daily interactions. However, the linear contact",
    "term was not statistically significant, and the",
    "quadratic term indicated a non-linear pattern.",
    "This pattern should be interpreted cautiously",
    "because the analysis is observational and may",
    "be affected by unmeasured confounding, measurement",
    "limitations and the structure of the available data."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Household and child nutrition findings provide",
    "useful descriptive context. Nevertheless, these",
    "datasets could not be linked reliably to the",
    "participant-level pneumonia outcome. Therefore,",
    "they cannot establish whether household or",
    "nutritional characteristics were associated",
    "with pneumonia in individual participants."
  )
)

# ------------------------------------------------------------
# STEP 16: STRENGTHS AND LIMITATIONS
# ------------------------------------------------------------

doc <- add_heading(
  doc,
  "9. STRENGTHS AND LIMITATIONS",
  1
)

doc <- add_heading(doc, "9.1 Strengths", 2)

strengths <- c(
  "The analysis included 509 participant records.",
  "Multiple datasets were cleaned and assessed systematically.",
  "Social contact characteristics were described using 4,731 contactee records.",
  "Appropriate descriptive and inferential statistical methods were applied.",
  "Multicollinearity and model functional form were assessed."
)

for (item in strengths) {
  
  doc <- body_add_par(
    doc,
    paste0("• ", item)
  )
  
}

doc <- add_heading(doc, "9.2 Limitations", 2)

limitations <- c(
  "The cross-sectional nature of the data limits causal interpretation.",
  "Household records could not be linked to individual pneumonia outcomes because a compatible participant-level household identifier was unavailable.",
  "Child nutrition records could not be linked reliably to the participant-level pneumonia outcome.",
  "Some household-size values may have been imputed or otherwise transformed and were excluded from the final adjusted model pending verification.",
  "The contact-setting variable contained combinations of multiple settings and could not be interpreted as a simple single-response variable.",
  "The contacts_day variable represented the day contacts were reported, not the number of contacts occurring on each weekday.",
  "The available data may not include all relevant confounding variables.",
  "The quadratic contact relationship should be interpreted cautiously and requires validation in further analyses."
)

for (item in limitations) {
  
  doc <- body_add_par(
    doc,
    paste0("• ", item)
  )
  
}

# ------------------------------------------------------------
# STEP 17: CONCLUSION
# ------------------------------------------------------------

doc <- add_heading(doc, "10. CONCLUSION", 1)

doc <- add_paragraph(
  doc,
  paste(
    "Recorded pneumonia was present in approximately",
    "one-third of the 509 participants. Age group was",
    "an important factor associated with pneumonia",
    "status in the adjusted analysis. Children younger",
    "than five years had higher adjusted odds compared",
    "with participants aged 15–29 years, while those",
    "aged 50 years and above had lower adjusted odds."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "The relationship between total social contacts",
    "and pneumonia was non-linear in the fitted model.",
    "Household and child nutrition findings were",
    "descriptive and should not be interpreted as",
    "individual-level risk-factor associations."
  )
)

# ------------------------------------------------------------
# STEP 18: RECOMMENDATIONS
# ------------------------------------------------------------

doc <- add_heading(doc, "11. RECOMMENDATIONS", 1)

recommendations <- c(
  "Strengthen respiratory infection prevention and early case identification among young children.",
  "Improve the completeness and consistency of participant, household and nutrition identifiers to support valid dataset linkage.",
  "Conduct further analyses using additional potential confounding variables where available.",
  "Investigate social contact patterns using appropriate longitudinal or more detailed contact measurements.",
  "Verify household-size data and the original measurement procedures before using these variables in adjusted models.",
  "Undertake further research to validate the observed non-linear association between social contacts and pneumonia."
)

for (item in recommendations) {
  
  doc <- body_add_par(
    doc,
    paste0("• ", item)
  )
  
}

# ------------------------------------------------------------
# STEP 19: REFERENCES
# ------------------------------------------------------------

doc <- add_heading(doc, "12. REFERENCES", 1)

doc <- add_paragraph(
  doc,
  paste(
    "van Zandvoort et al. (2022). Social contacts and",
    "other risk factors for respiratory infections",
    "among internally displaced people in Somaliland.",
    "Epidemics, 41, 100625."
  )
)

doc <- add_paragraph(
  doc,
  paste(
    "Note: Complete the author list, DOI and any",
    "additional references using the original",
    "published article and the study protocol."
  )
)

# ------------------------------------------------------------
# STEP 20: SAVE WORD REPORT
# ------------------------------------------------------------

print(
  doc,
  target = report_file
)

# ------------------------------------------------------------
# STEP 21: VERIFY REPORT
# ------------------------------------------------------------

report_check <- data.frame(
  File = basename(report_file),
  Exists = file.exists(report_file),
  Size_KB = ifelse(
    file.exists(report_file),
    round(file.info(report_file)$size / 1024, 2),
    NA
  )
)

print(report_check)

write.csv(
  report_check,
  "06_Report/17_01_Report_Saved_Check.csv",
  row.names = FALSE
)

cat("\n============================================\n")
cat("FILE 17 REPORT PREPARATION COMPLETED\n")
cat("============================================\n")
