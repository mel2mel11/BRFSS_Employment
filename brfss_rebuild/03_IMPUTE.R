# 03_IMPUTE.R
#
# multiple imputation using MICE
# looking into employment, income, health for 2023-2025
# USE MID APPROACH
#
# IMPUTED VARIABLES:
#   1. EMPLOY1       Employment status
#   2. INCOME3       Household income
#   3. EDUCA         Education
#   4. MARITAL       Marital status
#   5. CHILDREN_CAT  Children in household (Yes/No)
#   6. SMOKING       Smoking status
#   7. ALCOHOL       Heavy drinking (Yes/No)
#
# MID APPROACH, now imputed:(outcomes)
#   General health (GENHLTH)
#   Mental health (MENTHLTH)
#
# Current imputation notes:
#   - m = 5 imputations - NEED TO INCREASE TO 25
#   - maxit = 5 iterations
#
# MULTIPLE IMPUTATION, THEN DELETION (MID):
#   - Impute missing exposure, covariates, and health outcomes.
#   - Allow the health outcomes to predict other missing variables.
#   - Script 04 will restore the original observed health outcomes
#     and their missingness from 02_clean.rds.
#   - Final regression models will exclude respondents whose
#     outcome was originally missing, separately for each outcome.
#
# Original BRFSS variable codes are preserved in 02_CLEAN.R.
# Meaningful categories are created here BEFORE imputation.
# Note: add '_METSTAT','_BMI5CAT','CHECKUP1' to auxiliary vars
# Currently left out for ease of imputation.


# 1. packages and import cleaned data
library(mice)
library(dplyr)

d <- readRDS("data/processed/02_clean.rds")
cat("# of Respondents:", nrow(d), "\n")


# 2. CREATE AUXILIARY HEALTH PREDICTORS
# General health (GENHLTH) and mental health (MENTHLTH)
# will now be imputed directly as part of MID.
#
# Physical health (PHYSHLTH) remains an auxiliary predictor.
# Missing physical health values are temporarily replaced
# with the observed median, while a missingness indicator
# identifies respondents whose original value was missing.
#
# This is a pragmatic approach to retain respondents.
# Physical health itself is NOT an imputation target.

aux <- function(x) {
  
  miss <- as.integer(is.na(x))
  
  fill <- median(x, na.rm = TRUE)
  
  if (!is.finite(fill)) {
    stop("An auxiliary variable has no observed values.")
  }
  
  list(
    value = replace(x, is.na(x), fill),
    missing = miss
  )
}

physical <- aux(d$PHYSHLTH)


# 3. PREPARE NEW IMPUTATION VALUES
# Certain categorical variables are grouped BEFORE imputation
# because their combined categories are meaningful for the
# analysis. The original BRFSS codes remain in 02_clean.rds.

# _____ EDUCATION _____
# EDUCA:
# 1 = Never attended school or only kindergarten
# 2 = Elementary
# 3 = Some high school
# 4 = High school graduate
# 5 = Some college or technical school
# 6 = College graduate
#
# Analysis categories:
# 1 = High school or less
# 2 = Some college
# 3 = College graduate
education_group <- case_when(
  d$EDUCA %in% 1:4 ~ 1L,
  d$EDUCA == 5 ~ 2L,
  d$EDUCA == 6 ~ 3L,
  TRUE ~ NA_integer_
)

# _____ MARITAL STATUS _____
# MARITAL:
# 1 = Married
# 2 = Divorced
# 3 = Widowed
# 4 = Separated
# 5 = Never married
# 6 = Unmarried couple
#
# Analysis categories:
# 1 = Married/Partnered
# 2 = Divorced/Widowed/Separated
# 3 = Never married
marital_group <- case_when(
  d$MARITAL %in% c(1, 6) ~ 1L,
  d$MARITAL %in% c(2, 3, 4) ~ 2L,
  d$MARITAL == 5 ~ 3L,
  TRUE ~ NA_integer_
)


# _____ CHILDREN _____
# CHILDREN:
# 0 = No children
# 1-87 = Number of children
#
# Analysis categories:
# 0 = No children
# 1 = One or more children
children_binary <- ifelse(
  is.na(d$CHILDREN),
  NA_integer_,
  as.integer(d$CHILDREN > 0)
)

# _____ SMOKING _____
# _SMOKER3:
# 1 = Current smoker, every day
# 2 = Current smoker, some days
# 3 = Former smoker
# 4 = Never smoked
#
# Analysis categories:
# 1 = Never
# 2 = Former
# 3 = Current
smoking_group <- case_when(
  d$smoking_code == 4 ~ 1L,
  d$smoking_code == 3 ~ 2L,
  d$smoking_code %in% c(1, 2) ~ 3L,
  TRUE ~ NA_integer_
)

# _____ HEAVY DRINKING _____
# alcohol_code:
# 1 = No heavy drinking
# 2 = Heavy drinking
# Already binary, so no additional grouping needed.
alcohol_original <- d$alcohol_code


# 4. BUILD MICE DATA
# IMPUTATION TARGETS:
# Employment, income, education, marital status, children,
# smoking, alcohol, general health, and mental health.
#
# PREDICTORS:
# Age, sex, race, year, state, log survey weight,
# physical health, and the other imputation targets.
#
# Health outcomes are imputed here, but their original
# missingness will be restored in Script 04 for MID.

mi <- data.frame(
  
  # _____ EMPLOYMENT _____
  # Keep original eight categories.
  EMPLOY1 = factor(
    d$EMPLOY1,
    levels = 1:8
  ),
  
  # _____ HOUSEHOLD INCOME _____
  # Keep original 11 ordered categories.
  INCOME3 = ordered(
    d$INCOME3,
    levels = 1:11
  ),
  
  # _____ EDUCATION _____
  # Three ordered categories, created before imputation.
  EDUCA = ordered(
    education_group,
    levels = 1:3
  ),
  
  # _____ MARITAL STATUS _____
  # Three meaningful categories, created before imputation.
  MARITAL = factor(
    marital_group,
    levels = 1:3
  ),
  
  # _____ CHILDREN _____
  # Binary: No children / One or more children.
  CHILDREN_CAT = factor(
    children_binary,
    levels = 0:1
  ),
  
  # _____ SMOKING _____
  # Three categories: Never / Former / Current.
  SMOKING = factor(
    smoking_group,
    levels = 1:3
  ),
  
  # _____ HEAVY DRINKING _____
  # Binary: No / Yes.
  ALCOHOL = factor(
    alcohol_original,
    levels = 1:2
  ),
  
  # _____ GENERAL HEALTH OUTCOME _____
  # Five ordered categories:
  # 1 = Excellent, 2 = Very good, 3 = Good,
  # 4 = Fair, 5 = Poor.
  GENHLTH = ordered(
    d$GENHLTH,
    levels = 1:5
  ),
  
  # _____ MENTAL HEALTH OUTCOME _____
  # Number of poor mental health days (0-30).
  # Imputed using predictive mean matching.
  MENTHLTH = d$MENTHLTH,
  
  # _____ DEMOGRAPHIC PREDICTORS _____
  age = d$age,
  sex = factor(d$sex),
  race = factor(d$race),
  year = factor(d$year),
  state = factor(d$state),
  
  # _____ SURVEY WEIGHT PREDICTOR _____
  log_weight = d$log_weight,
  
  
  # _____ AUXILIARY PHYSICAL HEALTH PREDICTORS _____
  physical_days = physical$value,
  physical_missing = physical$missing
)


# 5. DEFINE IMPUTATION TARGETS
# Seven original targets plus two health outcomes.
# All nine variables can predict one another.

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


# 6. CHECK MISSINGNESS PRE IMPUTATION

missing_counts <- colSums(
  is.na(mi[, targets, drop = FALSE])
)

missing_percent <- round(100 * missing_counts / nrow(mi), 2)

missing_summary <- data.frame(
  variable = targets,
  missing_n = as.integer(missing_counts),
  missing_percent = as.numeric(missing_percent)
)

print(missing_summary)

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  missing_summary,
  "data/processed/03_missingness_before_imputation.csv",
  row.names = FALSE
)


# 7.CREATE MICE METHODS
methods <- mice::make.method(mi)
methods[] <- ""

# Unordered categorical variables: polyreg
methods["EMPLOY1"] <- "polyreg"
methods["MARITAL"] <- "polyreg"
methods["SMOKING"] <- "polyreg"

# Ordered categorical variables: polr
methods["INCOME3"] <- "polr"
methods["EDUCA"] <- "polr"
methods["GENHLTH"] <- "polr"

# Binary categorical variables: logreg
methods["CHILDREN_CAT"] <- "logreg"
methods["ALCOHOL"] <- "logreg"

# mental health days- predictive mean matching 0-30 days
methods["MENTHLTH"] <- "pmm"

# no missing observations
methods[targets[missing_counts == 0]] <- ""


# 8. CREATE PREDICTOR MATRIX
pred <- mice::make.predictorMatrix(mi)
pred[,] <- 0

# variables with active imputation method
active_targets <- targets[methods[targets] != ""]

for (target in active_targets) {
  
  pred[
    target,
    setdiff(names(mi), target)
  ] <- 1
  
}

# Only active imputation targets need predictor rows.
# Predictor-only variables are not imputed.

stopifnot(
  all(diag(pred) == 0),
  all(pred[active_targets, , drop = FALSE] >= 0)
)

# 9. IMPUTATION SETTINGS CHECK
# Confirm both health outcomes are included
# as imputation targets.

stopifnot(
  "GENHLTH" %in% targets,
  "MENTHLTH" %in% targets,
  methods["GENHLTH"] %in% c("polr", ""),
  methods["MENTHLTH"] %in% c("pmm", "")
)


# Confirm all predictor-only variables are complete.
# The health outcomes are no longer predictor-only.

predictor_only <- setdiff(
  names(mi),
  targets
)

stopifnot(
  all(
    colSums(
      is.na(mi[, predictor_only, drop = FALSE])
    ) == 0
  )
)


# Confirm respondent count is unchanged.

stopifnot(
  nrow(mi) == nrow(d)
)


cat("\nImputation methods:\n")
print(methods[targets])

cat("\nMissingness in health outcomes:\n")
print(missing_summary[
  missing_summary$variable %in% c("GENHLTH", "MENTHLTH"),
])

# 10. RUN MICE
# Takes a long time to run, prepare yourself!!

set.seed(12345)

imp <- mice(
  mi,
  m = 5,
  maxit = 5,
  method = methods,
  predictorMatrix = pred,
  seed = 20261012,
  printFlag = TRUE
)


# 11. CHECK IMPUTATION DIAGNOSTICS
#
cat("\nMICE summary:\n")
print(imp)

cat("\nLogged events:\n")
print(imp$loggedEvents)


# Check if missing values remain, using completed dataset #1

completed_check <- mice::complete(
  imp,
  action = 1
)

# Check that both health outcomes have been completed.

cat("\nMissing values in completed health outcomes:\n")

print(
  colSums(
    is.na(
      completed_check[, c("GENHLTH", "MENTHLTH"), drop = FALSE]
    )
  )
)


# Compare observed and imputed distributions of
# the health outcomes.

cat("\nObserved general health distribution:\n")
print(table(d$GENHLTH, useNA = "ifany"))

cat("\nCompleted general health distribution:\n")
print(table(completed_check$GENHLTH, useNA = "ifany"))

cat("\nObserved mental health summary:\n")
print(summary(d$MENTHLTH))

cat("\nCompleted mental health summary:\n")
print(summary(completed_check$MENTHLTH))

cat("\nMissing values after imputation:\n")

print(
  colSums(
    is.na(
      completed_check[, targets, drop = FALSE]
    )
  )
)

# 12. SAVE IMPUTATION
saveRDS(imp, "data/processed/03_mice.rds")

cat("\nImputation object saved.\n")


# 13. Check convergence through trace plots
plot(imp)
plot(imp, c("EMPLOY1"))

# 14. Script Complete Message
message("Script 03 Imputation complete.")
