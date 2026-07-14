################################################################################
# Dental Caries Analysis in Children from Urban Informal Settlements
#
# Description:
#   Epidemiological analysis of dental caries and associated factors.
#
# Analyses:
#   1. Import dataset
#   2. Descriptive analysis (Table 1)
#   3. Multivariable logistic regression
#
# Author: Juan Pablo Aguilar Ticona
################################################################################


#===============================================================================
# 1. Load packages
#===============================================================================

library(readxl)
library(dplyr)
library(forcats)
library(gtsummary)
library(sjPlot)


#===============================================================================
# 2. Import dataset
#===============================================================================

db <- read_excel("dataset/db_caries_v2.xlsx")


#===============================================================================
# 3. Descriptive analysis (Table 1)
#===============================================================================

tbl_caries <- db %>%
  select(
    # Outcome
    caries,
    
    # Child characteristics
    Sex,
    Age_years,
    
    # Caregiver characteristics
    Caregiver_sex,
    Escolaridade_simplificada,
    Occupation,
    Income,
    Household_size,
    
    # Dental examination
    CPOD,
    CEOD,
    Lesion_permanent,
    Lesion_primary,
    
    # Oral hygiene
    Toothpaste_use,
    Floss_use,
    Dental_visit,
    
    # Nutritional assessment
    Weight,
    Height,
    BMI_percentile,
    Nutritional_status,
    
    # Cariogenic diet
    Sweets_collapsed,
    Snacks_collapsed,
    Softdrinks_collapsed
  ) %>%
  tbl_summary(
    by = caries,
    missing = "no",
    
    type = list(
      CPOD ~ "continuous",
      CEOD ~ "continuous"
    ),
    
    statistic = list(
      all_continuous() ~ "{median} ({p25} — {p75})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    
    digits = list(
      all_continuous() ~ 1,
      p.value ~ 3
    ),
    
    label = list(
      
      # Child characteristics
      Sex ~ "Child's sex",
      Age_years ~ "Age (years)",
      
      # Dental examination
      CPOD ~ "DMFT index",
      CEOD ~ "dmft index",
      Lesion_permanent ~ "Caries in permanent teeth",
      Lesion_primary ~ "Caries in primary teeth",
      
      # Nutritional assessment
      Weight ~ "Weight (kg)",
      Height ~ "Height (cm)",
      BMI_percentile ~ "BMI percentile",
      Nutritional_status ~ "Nutritional diagnosis",
      
      # Caregiver characteristics
      Caregiver_sex ~ "Caregiver's sex",
      Escolaridade_simplificada ~ "Caregiver's education",
      Occupation ~ "Caregiver's occupation",
      Income ~ "Household income",
      Household_size ~ "Number of household members",
      
      # Oral hygiene
      Toothpaste_use ~ "Use of toothpaste",
      Floss_use ~ "Use of dental floss",
      Dental_visit ~ "Dental visit in the past year",
      
      # Diet
      Sweets_collapsed ~ "Consumption of sweets",
      Snacks_collapsed ~ "Consumption of salty snacks",
      Softdrinks_collapsed ~ "Consumption of soft drinks"
    )
  ) %>%
  add_overall() %>%
  add_p() %>%
  bold_labels() %>%
  modify_header(label ~ "**Variable**") %>%
  modify_spanning_header(
    c("stat_1", "stat_2") ~ "**Caries status**"
  )

tbl_caries


#===============================================================================
# 4. Prepare outcome variable
#===============================================================================

db$caries <- factor(db$caries)
db$caries <- forcats::fct_rev(db$caries)


#===============================================================================
# 5. Multivariable logistic regression
#===============================================================================

model_full <- glm(
  caries ~
    Age_years +
    Nutritional_status +
    Toothpaste_use +
    Floss_use +
    Sweets_collapsed +
    Snacks_collapsed +
    Occupation,
  data = db,
  family = binomial
)

summary(model_full)


#===============================================================================
# 6. Backward variable selection
#===============================================================================

model_final <- step(model_full, direction = "backward")

summary(model_final)


#===============================================================================
# 7. Regression table
#===============================================================================

sjPlot::tab_model(model_final)



