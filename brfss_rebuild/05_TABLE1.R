
# 05_TABLE1.R
#
# BRFSS 2023-2025: Descriptive characteristics by employment-income group
#
# Table 1A: Observed, unweighted
# Table 1B: After imputation (MID), unweighted
# Table 1C: After imputation (MID), survey-weighted
#
# Tables 1B and 1C use completed imputation #1 from Script 04.
# They do NOT pool descriptive estimates across all five imputations.
#
# MID APPROACH:
# General health and mental health were imputed during MICE
# to help estimate missing exposure and covariate values.
#
# Script 04 then restored the original health outcome values
# and missingness. Therefore, Tables 1B and 1C may still
# show missing values for both health outcomes.
#
# TABLE 1C SURVEY DESIGN:
# Uses pooled BRFSS weights without PSU/strata specification
# to improve calculation speed for descriptive percentages.
# Full complex survey design is retained for regression models.


# 1. LOAD PACKAGES AND IMPORT DATA

library(dplyr)
library(tidyr)
library(purrr)
library(gtsummary)
library(gt)
library(survey)

options(survey.lonely.psu = "adjust")

dir.create(
  "results/tables",
  recursive = TRUE,
  showWarnings = FALSE
)

observed <- readRDS("data/processed/04_observed.rds")
imputed <- readRDS("data/processed/04_imputed_datasets.rds")

stopifnot(
  is.list(imputed),
  length(imputed) > 0
)

# Use MID analysis dataset from completed imputation #1.
completed <- imputed[[1]]

cat("Observed sample size:", nrow(observed), "\n")
cat("MID sample size:", nrow(completed), "\n")


# 2. DEFINE EMPLOYMENT-INCOME GROUPS
#
# Table 1A includes separate groups for wage workers
# and self-employed respondents with missing income.
#
# Tables 1B and 1C use the six final exposure groups
# after employment and income imputation.
#
# Respondents who are unemployed or not in the labor
# force remain in their respective groups regardless
# of household income.

make_exposure <- function(df, include_missing = FALSE) {
  
  df <- df %>%
    mutate(
      employment_income = as.character(employment_income)
    )
  
  if (include_missing) {
    
    df <- df %>%
      mutate(
        employment_income = case_when(
          EMPLOY1 == 1 & is.na(INCOME3) ~
            "Wage worker - missing income",
          
          EMPLOY1 == 2 & is.na(INCOME3) ~
            "Self-employed - missing income",
          
          TRUE ~ employment_income
        )
      )
  }
  
  group_order <- c(
    "High-income wage worker",
    "Low-income wage worker",
    "Wage worker - missing income",
    "High-income self-employed",
    "Low-income self-employed",
    "Self-employed - missing income",
    "Unemployed",
    "Not in labor force"
  )
  
  df$employment_income <- factor(
    df$employment_income,
    levels = group_order
  )
  
  # Remove unused exposure categories.
  # Tables 1B/1C should contain only six groups.
  df$employment_income <- droplevels(df$employment_income)
  
  df
}

observed <- make_exposure(observed, TRUE)
completed <- make_exposure(completed, FALSE)


# 3. PREPARE TABLE INFORMATION
#
# Create readable categorical variables for the tables.
#
# Most analysis variables were already constructed
# in Script 04. Health outcomes are labeled here
# for descriptive presentation.
#
# Missing health outcomes remain missing under MID.

prepare_table_data <- function(df) {
  
  df %>%
    mutate(
      
      # _____ CHILDREN IN HOUSEHOLD _____
      
      children_group = case_when(
        is.na(CHILDREN_CAT) ~ NA_character_,
        CHILDREN_CAT == 0 ~ "No children",
        CHILDREN_CAT > 0 ~ "One or more children"
      ),
      
      children_group = factor(
        children_group,
        levels = c(
          "No children",
          "One or more children"
        )
      ),
      
      
      # _____ GENERAL HEALTH _____
      # 0 = Excellent/Very good/Good
      # 1 = Fair/Poor
      #
      # Original missing outcomes remain NA.
      
      general_health = factor(
        case_when(
          poor_general_health == 1 ~ "Fair/Poor",
          poor_general_health == 0 ~
            "Excellent/Very good/Good",
          TRUE ~ NA_character_
        ),
        levels = c(
          "Excellent/Very good/Good",
          "Fair/Poor"
        )
      ),
      
      
      # _____ MENTAL HEALTH _____
      # 0 = 0-13 poor mental health days
      # 1 = 14-30 poor mental health days
      
      mental_health = factor(
        case_when(
          poor_mental_health_14d == 1 ~ "14+ days",
          poor_mental_health_14d == 0 ~ "0-13 days",
          TRUE ~ NA_character_
        ),
        levels = c(
          "0-13 days",
          "14+ days"
        )
      )
    )
}

observed <- prepare_table_data(observed)
completed <- prepare_table_data(completed)


# _____ VARIABLES INCLUDED IN TABLE 1 _____

table_vars <- c(
  "age_model",
  "sex_group",
  "race_group",
  "marital_group",
  "education_group",
  "income_group",
  "children_group",
  "smoking_group",
  "alcohol_group",
  "general_health",
  "mental_health"
)

stopifnot(
  all(table_vars %in% names(observed)),
  all(table_vars %in% names(completed))
)


# 4. CREATE SAMPLE FLOW
#
# Show how missing employment/income affects
# the observed Table 1A exposure groups.
#
# After imputation, all eligible respondents should
# have an employment-income exposure category.
#
# Outcome missingness does not remove respondents
# from these descriptive tables.

table1a_data <- observed %>%
  filter(!is.na(employment_income)) %>%
  droplevels()

table1b_data <- completed %>%
  filter(!is.na(employment_income)) %>%
  droplevels()


sample_flow <- tibble(
  measure = c(
    "Eligible adults ages 18-64",
    "Missing employment",
    "Wage workers missing income",
    "Self-employed missing income",
    "Table 1A included",
    "Table 1B/1C included",
    "Originally missing general health",
    "Originally missing mental health"
  ),
  
  n = c(
    nrow(observed),
    
    sum(is.na(observed$EMPLOY1)),
    
    sum(
      observed$EMPLOY1 == 1 & is.na(observed$INCOME3),
      na.rm = TRUE
    ),
    
    sum(
      observed$EMPLOY1 == 2 & is.na(observed$INCOME3),
      na.rm = TRUE
    ),
    
    nrow(table1a_data),
    
    nrow(table1b_data),
    
    sum(is.na(observed$GENHLTH)),
    
    sum(is.na(observed$MENTHLTH))
  )
)

print(sample_flow)

write.csv(
  sample_flow,
  "results/tables/table1_sample_flow.csv",
  row.names = FALSE
)


# _____ SAMPLE VALIDATION _____

stopifnot(
  nrow(observed) == nrow(completed),
  nrow(table1b_data) == nrow(completed)
)

cat("\nTable 1A included:", nrow(table1a_data), "\n")
cat("Table 1B/1C included:", nrow(table1b_data), "\n")


# 5. TABLE LABELS

table_labels <- list(
  age_model ~ "Age",
  sex_group ~ "Sex",
  race_group ~ "Race/ethnicity",
  marital_group ~ "Marital status",
  education_group ~ "Education",
  income_group ~ "Household income",
  children_group ~ "Children in household",
  smoking_group ~ "Smoking status",
  alcohol_group ~ "Heavy drinking",
  general_health ~ "General health",
  mental_health ~ "Poor mental health days"
)


# 6. TABLE 1A: OBSERVED, UNWEIGHTED
#
# Uses unimputed data.
#
# Includes additional employment-income groups for
# wage workers and self-employed respondents whose
# household income was originally missing.
#
# Reports observed counts and column percentages.
# Missing values are displayed where applicable.

table1A <- table1a_data %>%
  select(
    employment_income,
    all_of(table_vars)
  ) %>%
  tbl_summary(
    by = employment_income,
    missing = "ifany",
    missing_text = "Missing",
    statistic = all_categorical() ~ "{n} ({p}%)",
    label = table_labels
  ) %>%
  add_overall() %>%
  bold_labels()


# 7. TABLE 1B: IMPUTED, UNWEIGHTED
#
# Uses completed imputation #1 with MID.
#
# Employment, income, and other imputed covariates
# should no longer have missing values.
#
# General and mental health retain their original
# missingness because of MID.
#
# Reports unweighted counts and column percentages.

table1B <- table1b_data %>%
  select(
    employment_income,
    all_of(table_vars)
  ) %>%
  tbl_summary(
    by = employment_income,
    missing = "ifany",
    missing_text = "Missing",
    statistic = all_categorical() ~ "{n} ({p}%)",
    label = table_labels
  ) %>%
  add_overall() %>%
  bold_labels()


# 8. TABLE 1C: IMPUTED, SURVEY-WEIGHTED
#
# Uses completed imputation #1 with MID.
#
# For descriptive point estimates, use weights-only
# survey design to reduce computation time.
#
# This retains pooled survey-weighted percentages.
# It does NOT account for clustering/stratification
# when estimating standard errors or confidence intervals.
#
# Regression models in Scripts 06 and 07 will continue
# to use the full survey design with PSUs and strata.


# _____ SURVEY DESIGN _____

design <- svydesign(
  ids = ~1,
  weights = ~weight_3yr,
  data = table1b_data
)


# _____ CREATE TABLE 1C _____

table1C <- design %>%
  tbl_svysummary(
    by = employment_income,
    include = all_of(table_vars),
    
    # Unweighted respondent counts and
    # survey-weighted column percentages.
    
    statistic = all_categorical() ~
      "{n_unweighted} ({p}%)",
    
    missing = "ifany",
    missing_text = "Missing",
    
    label = table_labels
  ) %>%
  add_overall() %>%
  bold_labels()


# _____ FORMAT TABLE 1C _____

table1C_gt <- table1C %>%
  as_gt() %>%
  tab_header(
    title = "Table 1C. After Imputation - Survey-Weighted",
    subtitle = "BRFSS 2023-2025, ages 18-64"
  ) %>%
  tab_source_note(
    source_note = paste(
      "Completed imputation #1 (MID analysis dataset).",
      "Unweighted respondent counts and survey-weighted percentages.",
      "Pooled survey weights = annual weights / 3.",
      "General and mental health were imputed during MICE,",
      "then restored to their original observed values and",
      "missingness before descriptive analysis.",
      "Weights-only design used for descriptive point estimates."
    )
  )


# 9. SAVE TABLES

save_table <- function(tbl, title, note, filename) {
  
  output <- tbl %>%
    as_gt() %>%
    tab_header(
      title = title,
      subtitle = "BRFSS 2023-2025, adults ages 18-64"
    ) %>%
    tab_source_note(
      source_note = note
    )
  
  gtsave(output, filename)
}


# _____ TABLE 1A _____

save_table(
  table1A,
  "Table 1A. Before Imputation - Unweighted",
  paste(
    "Observed respondent counts and column percentages.",
    "Missing values shown.",
    "Wage workers and self-employed respondents with",
    "missing income are presented separately."
  ),
  "results/tables/table1A.html"
)


# _____ TABLE 1B _____

save_table(
  table1B,
  "Table 1B. After Imputation - Unweighted",
  paste(
    "Completed imputation #1 (MID analysis dataset).",
    "Unweighted respondent counts and column percentages.",
    "Original health outcome missingness retained."
  ),
  "results/tables/table1B.html"
)


# _____ TABLE 1C _____

gtsave(
  table1C_gt,
  "results/tables/table1C.html"
)


# _____ SAVE TABLE OBJECTS _____

saveRDS(
  list(
    A = table1A,
    B = table1B,
    C = table1C
  ),
  "data/processed/05_table1_objects.rds"
)


# 10. PRINT SUMMARY

cat("\nTable 1A exposure groups:\n")
print(
  table(
    table1a_data$employment_income,
    useNA = "ifany"
  )
)

cat("\nTable 1B/1C exposure groups:\n")
print(
  table(
    table1b_data$employment_income,
    useNA = "ifany"
  )
)

cat("\nHealth outcome missingness in MID dataset #1:\n")
print(
  colSums(
    is.na(
      table1b_data[, c("GENHLTH", "MENTHLTH")]
    )
  )
)


# 11. SCRIPT COMPLETE
message("All three Table 1 tables saved.")
message("Script 05 complete.")
