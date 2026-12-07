# 04_VARIABLES.R
# Construct analysis variables AFTER multiple imputation
# Implement the deletion portion of MID

# 1. import packages and data
library(dplyr)
library(mice)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

d <- readRDS("data/processed/02_clean.rds")
imp <- readRDS("data/processed/03_mice.rds")

# Nine variables are now imputed in Script 03.
# Includes seven original variables + two health outcomes.

targets <- c(
  "EMPLOY1",
  "INCOME3",
  "EDUCA",
  "MARITAL",
  "CHILDREN_CAT",
  "SMOKING",
  "ALCOHOL",
  "GENHLTH",
  "MENTHLTH"
)

# sanity check
stopifnot(
  all(targets %in% names(imp$data)),
  nrow(d) == nrow(imp$data)
)

# Convert factor-coded responses back to numeric codes.
to_code <- function(x) {
  if (is.factor(x)) {
    return(as.integer(as.character(x)))
  }
  as.numeric(x)
}

# 2. DERIVE ANALYSIS VARIABLES

# grouped_codes = FALSE:
#   Original BRFSS codes from Script 02.
#
# grouped_codes = TRUE:
#   Grouped codes from the completed MICE datasets.
#
# This distinction is important because education,
# marital status, and smoking were recoded before MICE.

make_vars <- function(x, grouped_codes = FALSE) {
  
  # _____ CHILDREN _____
  # CHILDREN:
  # 0 = No children
  # 1-87 = Number of children
  #
  # CHILDREN_CAT:
  # 0 = No children
  # 1 = One or more children
  
  if (!"CHILDREN_CAT" %in% names(x)) {
    
    x$CHILDREN_CAT <- ifelse(
      is.na(x$CHILDREN),
      NA_integer_,
      as.integer(x$CHILDREN > 0)
    )
  }
  
  
  # _____ SMOKING _____
  # Original BRFSS codes:
  # 1 = Current smoker, every day
  # 2 = Current smoker, some days
  # 3 = Former smoker
  # 4 = Never smoked
  #
  # Grouped codes:
  # 1 = Never
  # 2 = Former
  # 3 = Current
  
  if (!"SMOKING" %in% names(x)) {
    
    x$SMOKING <- case_when(
      x$smoking_code == 4 ~ 1L,
      x$smoking_code == 3 ~ 2L,
      x$smoking_code %in% c(1, 2) ~ 3L,
      TRUE ~ NA_integer_
    )
  }
  
  
  # _____ HEAVY DRINKING _____
  # 1 = No heavy drinking
  # 2 = Heavy drinking
  #
  # Already binary, so no additional grouping needed.
  
  if (!"ALCOHOL" %in% names(x)) {
    x$ALCOHOL <- x$alcohol_code
  }
  
  
  # _____ EDUCATION AND MARITAL STATUS _____
  #
  # For the observed dataset, recode original BRFSS
  # categories to match the grouped imputation variables.
  #
  # For completed datasets, these variables already
  # contain grouped codes from Script 03.
  
  if (!grouped_codes) {
    
    # Education:
    # 1-4 = High school or less
    # 5 = Some college
    # 6 = College graduate
    #
    # Grouped:
    # 1 = High school or less
    # 2 = Some college
    # 3 = College graduate
    
    x$EDUCA <- case_when(
      x$EDUCA %in% 1:4 ~ 1L,
      x$EDUCA == 5 ~ 2L,
      x$EDUCA == 6 ~ 3L,
      TRUE ~ NA_integer_
    )
    
    
    # Marital status:
    # 1 = Married
    # 2 = Divorced
    # 3 = Widowed
    # 4 = Separated
    # 5 = Never married
    # 6 = Unmarried couple
    #
    # Grouped:
    # 1 = Married/Partnered
    # 2 = Divorced/Widowed/Separated
    # 3 = Never married
    
    x$MARITAL <- case_when(
      x$MARITAL %in% c(1, 6) ~ 1L,
      x$MARITAL %in% c(2, 3, 4) ~ 2L,
      x$MARITAL == 5 ~ 3L,
      TRUE ~ NA_integer_
    )
  }
  
  
  # _____ CONSTRUCT ANALYSIS VARIABLES _____
  
  x %>%
    mutate(
      
      # _____ EMPLOYMENT _____
      # EMPLOY1:
      # 1 = Wage worker
      # 2 = Self-employed
      # 3-4 = Unemployed
      # 5-8 = Not in labor force
      
      employment = case_when(
        EMPLOY1 == 1 ~ "Wage worker",
        EMPLOY1 == 2 ~ "Self-employed",
        EMPLOY1 %in% 3:4 ~ "Unemployed",
        EMPLOY1 %in% 5:8 ~ "Not in labor force",
        TRUE ~ NA_character_
      ),
      
      
      # _____ HOUSEHOLD INCOME _____
      # INCOME3:
      # 1-6 = Under $50,000
      # 7-11 = $50,000 or more
      
      income_group = case_when(
        INCOME3 %in% 1:6 ~ "Under $50k",
        INCOME3 %in% 7:11 ~ "$50k+",
        TRUE ~ NA_character_
      ),
      
      
      # _____ EDUCATION _____
      # Grouped before imputation:
      # 1 = High school or less
      # 2 = Some college
      # 3 = College graduate
      
      education_group = factor(
        case_when(
          EDUCA == 1 ~ "High school or less",
          EDUCA == 2 ~ "Some college",
          EDUCA == 3 ~ "College graduate",
          TRUE ~ NA_character_
        ),
        levels = c(
          "High school or less",
          "Some college",
          "College graduate"
        )
      ),
      
      
      # _____ MAIN EXPOSURE _____
      # Six employment-income categories.
      #
      # Reference: High-income wage worker.
      #
      # Income is used to distinguish high/low income
      # among wage workers and self-employed respondents.
      # Unemployed and not-in-labor-force respondents
      # remain separate regardless of income.
      
      employment_income = case_when(
        EMPLOY1 == 1 & INCOME3 %in% 1:6 ~
          "Low-income wage worker",
        
        EMPLOY1 == 1 & INCOME3 %in% 7:11 ~
          "High-income wage worker",
        
        EMPLOY1 == 2 & INCOME3 %in% 1:6 ~
          "Low-income self-employed",
        
        EMPLOY1 == 2 & INCOME3 %in% 7:11 ~
          "High-income self-employed",
        
        EMPLOY1 %in% 3:4 ~ "Unemployed",
        
        EMPLOY1 %in% 5:8 ~ "Not in labor force",
        
        TRUE ~ NA_character_
      ),
      
      employment_income = factor(
        employment_income,
        levels = c(
          "High-income wage worker",
          "Low-income wage worker",
          "High-income self-employed",
          "Low-income self-employed",
          "Unemployed",
          "Not in labor force"
        )
      ),
      
      
      # _____ AGE: MAIN MODELS _____
      # Five categories for primary regression.
      
      age_model = case_when(
        age >= 18 & age <= 24 ~ "18-24",
        age >= 25 & age <= 34 ~ "25-34",
        age >= 35 & age <= 44 ~ "35-44",
        age >= 45 & age <= 54 ~ "45-54",
        age >= 55 & age <= 64 ~ "55-64",
        TRUE ~ NA_character_
      ),
      
      age_model = factor(
        age_model,
        levels = c(
          "18-24",
          "25-34",
          "35-44",
          "45-54",
          "55-64"
        )
      ),
      
      
      # _____ AGE: EFFECT MODIFICATION _____
      # Three categories.
      
      age_effect = case_when(
        age >= 18 & age <= 34 ~ "18-34",
        age >= 35 & age <= 49 ~ "35-49",
        age >= 50 & age <= 64 ~ "50-64",
        TRUE ~ NA_character_
      ),
      
      age_effect = factor(
        age_effect,
        levels = c("18-34", "35-49", "50-64")
      ),
      
      
      # _____ SEX _____
      # SEXVAR:
      # 1 = Male
      # 2 = Female
      
      sex_group = factor(
        case_when(
          sex == 1 ~ "Male",
          sex == 2 ~ "Female",
          TRUE ~ NA_character_
        ),
        levels = c("Male", "Female")
      ),
      
      
      # _____ RACE/ETHNICITY _____
      # Six BRFSS race/ethnicity categories.
      
      race_group = factor(
        case_when(
          race == 1 ~ "NH White",
          race == 2 ~ "NH Black",
          race == 3 ~ "NH Asian",
          race == 4 ~ "American Indian/Alaska Native",
          race == 5 ~ "Hispanic",
          race == 6 ~ "Other",
          TRUE ~ NA_character_
        ),
        levels = c(
          "NH White",
          "NH Black",
          "NH Asian",
          "American Indian/Alaska Native",
          "Hispanic",
          "Other"
        )
      ),
      
      
      # _____ MARITAL STATUS _____
      # Grouped before imputation:
      # 1 = Married/Partnered
      # 2 = Divorced/Widowed/Separated
      # 3 = Never married
      
      marital_group = factor(
        case_when(
          MARITAL == 1 ~ "Married/Partnered",
          MARITAL == 2 ~ "Divorced/Widowed/Separated",
          MARITAL == 3 ~ "Never married",
          TRUE ~ NA_character_
        ),
        levels = c(
          "Married/Partnered",
          "Divorced/Widowed/Separated",
          "Never married"
        )
      ),
      
      
      # _____ CHILDREN _____
      
      children_group = factor(
        case_when(
          CHILDREN_CAT == 0 ~ "No children",
          CHILDREN_CAT == 1 ~ "One or more children",
          TRUE ~ NA_character_
        ),
        levels = c(
          "No children",
          "One or more children"
        )
      ),
      
      
      # _____ SMOKING _____
      # Grouped before imputation:
      # 1 = Never
      # 2 = Former
      # 3 = Current
      
      smoking_group = factor(
        case_when(
          SMOKING == 1 ~ "Never",
          SMOKING == 2 ~ "Former",
          SMOKING == 3 ~ "Current",
          TRUE ~ NA_character_
        ),
        levels = c("Never", "Former", "Current")
      ),
      
      
      # _____ HEAVY DRINKING _____
      
      alcohol_group = factor(
        case_when(
          ALCOHOL == 1 ~ "No",
          ALCOHOL == 2 ~ "Yes",
          TRUE ~ NA_character_
        ),
        levels = c("No", "Yes")
      ),
      
      
      # _____ SURVEY YEAR _____
      
      year_group = factor(
        as.character(year),
        levels = c("2023", "2024", "2025")
      ),
      
      
      # _____ GENERAL HEALTH OUTCOME _____
      # GENHLTH:
      # 1 = Excellent
      # 2 = Very good
      # 3 = Good
      # 4 = Fair
      # 5 = Poor
      #
      # Binary outcome:
      # 0 = Excellent/Very good/Good
      # 1 = Fair/Poor
      
      poor_general_health = case_when(
        GENHLTH %in% 4:5 ~ 1L,
        GENHLTH %in% 1:3 ~ 0L,
        TRUE ~ NA_integer_
      ),
      
      
      # _____ MENTAL HEALTH OUTCOME _____
      # MENTHLTH:
      # 0-30 = Poor mental health days in past 30 days.
      #
      # Binary outcome:
      # 0 = 0-13 days
      # 1 = 14-30 days
      
      poor_mental_health_14d = case_when(
        MENTHLTH >= 14 & MENTHLTH <= 30 ~ 1L,
        MENTHLTH >= 0 & MENTHLTH < 14 ~ 0L,
        TRUE ~ NA_integer_
      )
    )
}

# 3. Save observed Data
# Used for Table 1A (unimputed, unweighted).
# Original outcome missingness is retained.
#
# Education, marital status, and smoking are grouped
# consistently with Script 03.

observed <- make_vars(d,grouped_codes = FALSE)
saveRDS(observed, "data/processed/04_observed.rds")

# 4. CREATE FULLY IMPUTED DATASETS
# Extract all completed datasets from MICE.
# All 9 imputation targets are transferred.
# General and mental health outcomes included for diagnostics.

# Original survey design variables and other BRFSS
# variables are retained from the cleaned dataset.
fully_imputed <- lapply(seq_len(imp$m), function(i) {
  
  # Extract completed imputation i.
  filled <- mice::complete(
    imp,
    action = i
  )
  
  # Start with cleaned original dataset.
  x <- d
  
  # Transfer all nine imputed variables.
  for (v in targets) {
    x[[v]] <- to_code(filled[[v]])
  }
  
  # Derive analysis variables using grouped codes.
  x <- make_vars(
    x,
    grouped_codes = TRUE
  )
  
  # Record imputation number.
  x$.imp <- i
  
  x
})

# 5. MULTIPLE IMPUTATION, THEN DELETION (MID)
#
# Restore original observed health outcomes from
# 02_clean.rds, including their missing values.
#
# We do not create duplicate health outcome variables
# inside the MICE imputation model.
#
# Missing outcomes are NOT removed here.
# They will be excluded separately for each outcome
# in Scripts 06 and 07.
#
# Example:
# A respondent with missing general health but observed
# mental health can still contribute to mental-health
# regression after covariate imputation.

completed <- lapply(fully_imputed, function(x) {
  
  # Restore original observed general health.
  x$GENHLTH <- d$GENHLTH
  
  # Restore original observed mental health.
  x$MENTHLTH <- d$MENTHLTH
  
  # Recalculate binary health outcomes after restoration.
  
  x$poor_general_health <- case_when(
    x$GENHLTH %in% 4:5 ~ 1L,
    x$GENHLTH %in% 1:3 ~ 0L,
    TRUE ~ NA_integer_
  )
  
  x$poor_mental_health_14d <- case_when(
    x$MENTHLTH >= 14 & x$MENTHLTH <= 30 ~ 1L,
    x$MENTHLTH >= 0 & x$MENTHLTH < 14 ~ 0L,
    TRUE ~ NA_integer_
  )
  
  x
})


# 6. VALIDATION
#
# Verify:
# 1. Five imputations were created.
# 2. All datasets retain the original sample size.
# 3. All nine targets are complete in fully imputed data.
# 4. Covariates remain complete in MID data.
# 5. Original health outcomes and missingness are restored.
# 6. Survey design variables are retained.


# _____ NUMBER OF IMPUTATIONS _____

stopifnot(
  length(fully_imputed) == 5,
  length(completed) == 5
)


# _____ SAMPLE SIZE _____

stopifnot(
  all(
    vapply(fully_imputed, nrow, integer(1)) == nrow(d)
  ),
  all(
    vapply(completed, nrow, integer(1)) == nrow(d)
  )
)


# _____ FULLY IMPUTED DATASETS _____

for (x in fully_imputed) {
  
  stopifnot(
    all(
      colSums(
        is.na(x[, targets, drop = FALSE])
      ) == 0
    )
  )
}


# _____ MID ANALYSIS DATASETS _____

covariate_targets <- setdiff(
  targets,
  c("GENHLTH", "MENTHLTH")
)

for (x in completed) {
  
  # Exposure and covariate targets must be complete.
  stopifnot(
    all(
      colSums(
        is.na(x[, covariate_targets, drop = FALSE])
      ) == 0
    )
  )
  
  # Original health outcomes must be unchanged.
  stopifnot(
    identical(x$GENHLTH, d$GENHLTH),
    identical(x$MENTHLTH, d$MENTHLTH)
  )
  
  # Original outcome missingness must be unchanged.
  stopifnot(
    identical(
      is.na(x$GENHLTH),
      is.na(d$GENHLTH)
    ),
    identical(
      is.na(x$MENTHLTH),
      is.na(d$MENTHLTH)
    )
  )
  
  # Derived binary outcomes must preserve missingness.
  stopifnot(
    identical(
      is.na(x$poor_general_health),
      is.na(d$GENHLTH)
    ),
    identical(
      is.na(x$poor_mental_health_14d),
      is.na(d$MENTHLTH)
    )
  )
}


# _____ OBSERVED VALUES MUST NOT CHANGE DURING MICE _____
#
# For each target, compare completed values against
# the original input wherever the value was observed.

for (i in seq_len(imp$m)) {
  
  filled <- mice::complete(
    imp,
    action = i
  )
  
  for (v in targets) {
    
    originally_observed <- !is.na(imp$data[[v]])
    
    stopifnot(
      identical(
        as.character(filled[[v]][originally_observed]),
        as.character(imp$data[[v]][originally_observed])
      )
    )
  }
}


# _____ SURVEY DESIGN VARIABLES _____

stopifnot(
  all(
    c(
      "weight_3yr",
      "weight_annual",
      "psu_year",
      "strata_year"
    ) %in% names(completed[[1]])
  )
)


# _____ CHECK MENTAL HEALTH IMPUTATIONS _____
#
# PMM should retain observed values between 0 and 30.
# Values should also be whole numbers.

for (x in fully_imputed) {
  
  stopifnot(
    all(x$MENTHLTH %in% 0:30)
  )
}


# 7. SAVE DATASETS
#
# Fully imputed datasets:
#   Used for diagnostics and comparisons.
#
# MID analysis datasets:
#   Used for Table 1 and regression analyses.

saveRDS(
  fully_imputed,
  "data/processed/04_fully_imputed_datasets.rds"
)

saveRDS(
  completed,
  "data/processed/04_imputed_datasets.rds"
)


# 8. PRINT SUMMARY

cat("\nEmployment-income groups:\n")

print(
  table(
    completed[[1]]$employment_income,
    useNA = "ifany"
  )
)


cat("\nRemaining missing values in MID dataset #1:\n")

print(
  colSums(
    is.na(
      completed[[1]][, targets, drop = FALSE]
    )
  )
)


cat("\nOriginal missing general health:",
    sum(is.na(d$GENHLTH)), "\n")

cat("Original missing mental health:",
    sum(is.na(d$MENTHLTH)), "\n")

cat("MID missing general health:",
    sum(is.na(completed[[1]]$GENHLTH)), "\n")

cat("MID missing mental health:",
    sum(is.na(completed[[1]]$MENTHLTH)), "\n")


# 9. SCRIPT COMPLETE

message("Script 04 complete.")
message("Fully imputed and MID datasets saved.")