# 08_RESULTS.R
# Extract and organize regression results

# 1. LOAD
library(dplyr)
library(purrr)
library(broom)
library(gt)
library(mice)

models <- readRDS("data/processed/primary_models.rds")
effect <- readRDS("data/processed/effect_modification.rds")

# 2. EXTRACT PRs
extract_results <- function(
    model,
    outcome,
    adjustment,
    model_type
) {
  
  # if pooled MICE 
  if (inherits(model, "mipo")) {
    
    s <- summary(
      model,
      conf.int = TRUE,
      exponentiate = FALSE
    )
    
    estimates <- tibble(
      term = s$term,
      PR = exp(s$estimate),
      CI_low = exp(s$`2.5 %`),
      CI_high = exp(s$`97.5 %`),
      p_value = s$p.value
    )
    
    # if ordinary regression
  } else {
    
    estimates <- broom::tidy(
      model,
      conf.int = TRUE,
      exponentiate = TRUE
    ) %>%
      transmute(
        term,
        PR = estimate,
        CI_low = conf.low,
        CI_high = conf.high,
        p_value = p.value
      )
  }
  
  estimates %>%
    filter(
      startsWith(term, "employment_income")
    ) %>%
    mutate(
      outcome = outcome,
      adjustment = adjustment,
      model = model_type,
      exposure = sub(
        "^employment_income",
        "",
        term
      )
    ) %>%
    select(
      outcome,
      adjustment,
      model,
      exposure,
      PR,
      CI_low,
      CI_high,
      p_value
    )
}

# ------------------------------------------------------------
# 3. COMBINE ALL MODELS
# ------------------------------------------------------------

all_results <- imap_dfr(
  models,
  function(outcome_models, outcome_name) {
    
    imap_dfr(
      outcome_models,
      function(adjustment_models, adjustment_name) {
        
        imap_dfr(
          adjustment_models,
          function(model, model_type) {
            
            extract_results(
              model,
              outcome_name,
              adjustment_name,
              model_type
            )
          }
        )
      }
    )
  }
)

# ------------------------------------------------------------
# 4. LABEL RESULTS
# ------------------------------------------------------------

all_results <- all_results %>%
  mutate(
    adjustment = recode(
      adjustment,
      model1 = "Model 1: Minimal",
      model2 = "Model 2: Full"
    ),
    
    model = recode(
      model,
      imputed_weighted = "Imputed, weighted",
      imputed_unweighted = "Imputed, unweighted",
      complete_case_weighted = "Complete case, weighted",
      complete_case_unweighted = "Complete case, unweighted"
    ),
    
    outcome = recode(
      outcome,
      health = "Poor general health",
      mental = "Frequent poor mental health"
    )
  )

# ------------------------------------------------------------
# 5. SAVE NUMERIC RESULTS
# ------------------------------------------------------------

write.csv(
  all_results,
  "results/tables/all_model_results.csv",
  row.names = FALSE
)

saveRDS(
  all_results,
  "data/processed/all_model_results.rds"
)

# ------------------------------------------------------------
# 6. FORMAT REPORTING TABLE
# ------------------------------------------------------------

display_results <- all_results %>%
  mutate(
    `PR (95% CI)` = sprintf(
      "%.2f (%.2f-%.2f)",
      PR,
      CI_low,
      CI_high
    ),
    
    `P-value` = ifelse(
      p_value < 0.001,
      "<0.001",
      sprintf("%.3f", p_value)
    )
  ) %>%
  select(
    Outcome = outcome,
    Adjustment = adjustment,
    Analysis = model,
    `Employment-income group` = exposure,
    `PR (95% CI)`,
    `P-value`
  )

result_table <- display_results %>%
  gt() %>%
  tab_header(
    title = "Employment-Income Groups and Health Outcomes",
    subtitle = "Reference: High-income wage workers"
  ) %>%
  tab_source_note(
    source_note = paste(
      "Model 1 adjusts for age, sex, race/ethnicity,",
      "marital status, and survey year.",
      "Model 2 additionally adjusts for smoking",
      "and heavy drinking.",
      "Prevalence ratios estimated using",
      "modified Poisson regression."
    )
  )

gtsave(
  result_table,
  "results/tables/all_model_results.html"
)

# ------------------------------------------------------------
# 7. PRIMARY RESULTS ONLY
# ------------------------------------------------------------

primary_results <- all_results %>%
  filter(
    model == "Imputed, weighted"
  )

write.csv(
  primary_results,
  "results/tables/primary_results.csv",
  row.names = FALSE
)

primary_table <- primary_results %>%
  mutate(
    `PR (95% CI)` = sprintf(
      "%.2f (%.2f-%.2f)",
      PR,
      CI_low,
      CI_high
    )
  ) %>%
  select(
    Outcome = outcome,
    Model = adjustment,
    Exposure = exposure,
    `PR (95% CI)`
  ) %>%
  gt() %>%
  tab_header(
    title = "Primary Survey-Weighted Results",
    subtitle = "Multiply imputed BRFSS 2023-2025"
  )

gtsave(
  primary_table,
  "results/tables/primary_results.html"
)

# ------------------------------------------------------------
# 8. EFFECT MODIFICATION
# ------------------------------------------------------------

write.csv(
  effect$interaction_table,
  "results/tables/interaction_tests.csv",
  row.names = FALSE
)

write.csv(
  effect$stratified_table,
  "results/tables/stratified_prevalence_ratios.csv",
  row.names = FALSE
)

# ------------------------------------------------------------
# 9. FINISH
# ------------------------------------------------------------

print(primary_results)

message("Results tables saved.")