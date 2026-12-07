# 07_EFFECT_MODIFICATION.R
#
# Two outcomes:
#   General health
#   Mental health
#
# Two adjustment stages:
#   Model 1: Minimal
#   Model 2: Full
#
# Five modifiers:
#   Age, race, marital status, year, sex
#
# Methods:
#   Survey-weighted modified Poisson regression
#   Multiple imputation
#   Pooled D1 interaction tests
#   Stratified prevalence ratios

# UPDATE: need to change this to only model 1

library(dplyr)
library(purrr)
library(survey)
library(mice)

options(survey.lonely.psu = "adjust")

# 1. Load
imputed <- readRDS(
  "data/processed/04_imputed_datasets.rds"
)

# 2. DETERMINE OUTCOMES AND MODIFIERS

outcomes <- c(
  health = "poor_general_health",
  mental = "poor_mental_health_14d"
)

modifiers <- c(
  Age = "age_effect",
  Race = "race_group",
  Marital = "marital_group",
  Year = "year_group",
  Sex = "sex_group"
)

# 3. DEFINE ADJUSTMENT SETS
model1_covariates <- c(
  "age_model",
  "sex_group",
  "race_group",
  "marital_group",
  "year_group"
)

model2_covariates <- c(
  model1_covariates,
  "smoking_group",
  "alcohol_group"
)

adjustment_sets <- list(
  model1 = model1_covariates,
  model2 = model2_covariates
)

exposure <- "employment_income"

# 4. SET REFERENCE LEVELS
prepare_data <- function(df) {
  
  df %>%
    mutate(
      employment_income = relevel(
        factor(employment_income),
        "High-income wage worker"
      ),
      
      age_model = relevel(
        factor(age_model),
        "18-24"
      ),
      
      age_effect = relevel(
        factor(age_effect),
        "18-34"
      ),
      
      sex_group = relevel(
        factor(sex_group),
        "Male"
      ),
      
      race_group = relevel(
        factor(race_group),
        "NH White"
      ),
      
      marital_group = relevel(
        factor(marital_group),
        "Married/Partnered"
      ),
      
      year_group = relevel(
        factor(year_group),
        "2023"
      ),
      
      smoking_group = relevel(
        factor(smoking_group),
        "Never"
      ),
      
      alcohol_group = relevel(
        factor(alcohol_group),
        "No"
      )
    )
}

imputed <- lapply(imputed, prepare_data)

# 5. CREATE DURVEY DESIGN
make_design <- function(
    df,
    weight_var = "weight_3yr"
) {
  
  svydesign(
    ids = ~psu_year,
    strata = ~strata_year,
    weights = as.formula(paste0("~", weight_var)),
    data = df,
    nest = TRUE
  )
}

# 6. FIT A MODEL ACROSS ALL IMPUTATIONS
fit_all <- function(
    formula,
    datasets = imputed,
    weight_var = "weight_3yr"
) {
  
  fits <- lapply(datasets, function(df) {
    
    vars <- all.vars(formula)
    
    df <- df[
      complete.cases(
        df[, vars, drop = FALSE]
      ),
      ,
      drop = FALSE
    ]
    
    svyglm(
      formula,
      design = make_design(df, weight_var),
      family = quasipoisson(link = "log")
    )
  })
  
  mice::as.mira(fits)
}

# 7. ADJUSTMENT VARIABLES FOR EACH MODIFIER
get_covariates <- function(model_name, modifier) {
  
  covariates <- adjustment_sets[[model_name]]
  
  # Age modification uses three age categories,
  # rather than the five-category main-model variable.
  
  if (modifier == "age_effect") {
    
    covariates <- setdiff(
      covariates,
      "age_model"
    )
    
    covariates <- c(
      covariates,
      "age_effect"
    )
  }
  
  covariates
}

# 8. EXTRACT POOLED PREVALENCE RATIOS
# Calculate exponentiated estimates and confidence intervals
# from the pooled regression coefficients.

extract_pr <- function(pooled) {
  
  s <- summary(
    pooled,
    conf.int = TRUE,
    exponentiate = FALSE
  )
  
  tibble(
    term = s$term,
    PR = exp(s$estimate),
    CI_low = exp(s$`2.5 %`),
    CI_high = exp(s$`97.5 %`),
    p_value = s$p.value
  )
}

# 9. INTERACTION TESTS
interaction_results <- list()
interaction_models <- list()

for (outcome_name in names(outcomes)) {
  
  outcome <- outcomes[[outcome_name]]
  
  for (model_name in names(adjustment_sets)) {
    
    for (modifier_name in names(modifiers)) {
      
      modifier <- modifiers[[modifier_name]]
      
      covariates <- get_covariates(
        model_name,
        modifier
      )
      
      # Model without the interaction.
      
      reduced_formula <- reformulate(
        c(exposure, covariates),
        response = outcome
      )
      
      # Model with the interaction.
      # Keep all main effects.
      
      full_formula <- reformulate(
        c(
          paste0(exposure, " * ", modifier),
          setdiff(covariates, modifier)
        ),
        response = outcome
      )
      
      key <- paste(
        outcome_name,
        model_name,
        modifier_name,
        sep = "_"
      )
      
      message("Interaction: ", key)
      
      reduced_fit <- fit_all(reduced_formula)
      
      full_fit <- fit_all(full_formula)
      
      interaction_models[[key]] <- full_fit
      
      # Pooled joint test of the interaction terms.
      
      test <- mice::D1(
        full_fit,
        reduced_fit
      )
      
      interaction_results[[key]] <- tibble(
        outcome = outcome_name,
        model = model_name,
        modifier = modifier_name,
        df1 = test$df1,
        df2 = test$df2,
        F_statistic = test$statistic,
        p_value = test$p.value
      )
    }
  }
}

interaction_table <- bind_rows(
  interaction_results
)

# 10. STRATIFIED MODELS

# Estimate employment-income PRs within each modifier level.
#
# Remove the stratifying variable from the adjustment set.
#
# For year-specific analyses, use the original annual
# survey weight rather than the pooled three-year weight.

stratified_models <- list()
stratified_results <- list()

for (outcome_name in names(outcomes)) {
  
  outcome <- outcomes[[outcome_name]]
  
  for (model_name in names(adjustment_sets)) {
    
    for (modifier_name in names(modifiers)) {
      
      modifier <- modifiers[[modifier_name]]
      
      strata <- levels(
        imputed[[1]][[modifier]]
      )
      
      for (stratum in strata) {
        
        key <- paste(
          outcome_name,
          model_name,
          modifier_name,
          stratum,
          sep = "_"
        )
        
        message("Stratified: ", key)
        
        # Subset every completed dataset.
        
        subsets <- lapply(imputed, function(df) {
          
          df[
            !is.na(df[[modifier]]) &
              df[[modifier]] == stratum,
            ,
            drop = FALSE
          ]
        })
        
        # Remove the stratification variable.
        # For age, remove both age representations.
        
        covariates <- adjustment_sets[[model_name]]
        
        if (modifier == "age_effect") {
          
          covariates <- setdiff(
            covariates,
            c("age_model", "age_effect")
          )
          
        } else {
          
          covariates <- setdiff(
            covariates,
            modifier
          )
        }
        
        f <- reformulate(
          c(exposure, covariates),
          response = outcome
        )
        
        # Annual weight for year-specific models.
        
        weight_var <- if (
          modifier == "year_group"
        ) {
          "weight_annual"
        } else {
          "weight_3yr"
        }
        
        # Record failed strata without terminating
        # all remaining analyses.
        
        fit <- tryCatch(
          fit_all(
            f,
            datasets = subsets,
            weight_var = weight_var
          ),
          
          error = function(e) {
            
            warning(
              "Stratum failed: ",
              key,
              ": ",
              conditionMessage(e)
            )
            
            NULL
          }
        )
        
        if (is.null(fit)) next
        
        pooled <- mice::pool(fit)
        
        stratified_models[[key]] <- pooled
        
        estimates <- extract_pr(pooled) %>%
          filter(
            startsWith(term, exposure)
          ) %>%
          mutate(
            outcome = outcome_name,
            model = model_name,
            modifier = modifier_name,
            stratum = stratum,
            exposure = sub(
              paste0("^", exposure),
              "",
              term
            )
          ) %>%
          select(
            outcome,
            model,
            modifier,
            stratum,
            exposure,
            PR,
            CI_low,
            CI_high,
            p_value
          )
        
        stratified_results[[key]] <- estimates
      }
    }
  }
}

stratified_table <- bind_rows(
  stratified_results
)

# 11. SAVE RESULTS

write.csv(
  interaction_table,
  "results/tables/interaction_tests.csv",
  row.names = FALSE
)

write.csv(
  stratified_table,
  "results/tables/stratified_prevalence_ratios.csv",
  row.names = FALSE
)

saveRDS(
  list(
    interactions = interaction_models,
    stratified = stratified_models,
    interaction_table = interaction_table,
    stratified_table = stratified_table
  ),
  "data/processed/effect_modification.rds"
)

# 12. VERIFY OUTPUT

print(interaction_table)

cat(
  "\nNumber of interaction combinations:",
  nrow(interaction_table),
  "\n"
)

stopifnot(
  nrow(interaction_table) == 20
)

message("Effect modification results saved.")