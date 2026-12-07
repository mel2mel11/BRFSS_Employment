# 09_FIGURES.R
#
# Create final figures
# 1. Forest plots of prevalence ratios
# 2. Survey-weighted descriptive outcome prevalence
# 3. Effect-modification forest plots
# 
# Need to adjust this script

library(dplyr)
library(ggplot2)
library(survey)

options(survey.lonely.psu = "adjust")

dir.create(
  "results/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 1. LOAD DATA
# ------------------------------------------------------------

results <- readRDS(
  "data/processed/all_model_results.rds"
)

effect <- readRDS(
  "data/processed/effect_modification.rds"
)

imputed <- readRDS(
  "data/processed/04_imputed_datasets.rds"
)

# ------------------------------------------------------------
# 2. LABELS
# ------------------------------------------------------------

outcome_labels <- c(
  health = "Fair/Poor General Health",
  mental = "Frequent Poor Mental Health"
)

group_order <- c(
  "Low-income wage worker",
  "High-income self-employed",
  "Low-income self-employed",
  "Unemployed",
  "Not in labor force"
)

model_order <- c(
  "Imputed, weighted",
  "Imputed, unweighted",
  "Complete case, weighted",
  "Complete case, unweighted"
)

# ------------------------------------------------------------
# 3. FOREST PLOTS
# ------------------------------------------------------------

make_forest <- function(outcome_name, adjustment_name) {
  
  df <- results %>%
    filter(
      outcome == outcome_name,
      adjustment == adjustment_name,
      is.finite(PR),
      is.finite(CI_low),
      is.finite(CI_high),
      CI_low > 0
    ) %>%
    mutate(
      exposure = factor(
        exposure,
        levels = rev(group_order)
      ),
      
      model = factor(
        model,
        levels = model_order
      )
    )
  
  ggplot(
    df,
    aes(
      x = PR,
      y = exposure,
      color = model
    )
  ) +
    geom_vline(
      xintercept = 1,
      linetype = "dashed",
      color = "gray50"
    ) +
    geom_errorbar(
      aes(
        xmin = CI_low,
        xmax = CI_high
      ),
      orientation = "y",
      position = position_dodge(width = 0.6),
      width = 0.3
    ) +
    geom_point(
      position = position_dodge(width = 0.6),
      size = 2.5
    ) +
    scale_x_log10() +
    labs(
      title = outcome_name,
      subtitle = paste(
        adjustment_name,
        "| Reference: High-income wage workers"
      ),
      x = "Prevalence Ratio (log scale)",
      y = NULL,
      color = "Analysis"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom"
    )
}

# Create one plot for each outcome and adjustment stage.

for (outcome_name in unique(results$outcome)) {
  
  for (adjustment_name in unique(results$adjustment)) {
    
    p <- make_forest(
      outcome_name,
      adjustment_name
    )
    
    filename <- paste0(
      "results/figures/forest_",
      gsub("[^a-zA-Z0-9]", "_", outcome_name),
      "_",
      gsub("[^a-zA-Z0-9]", "_", adjustment_name),
      ".png"
    )
    
    ggsave(
      filename,
      p,
      width = 10,
      height = 6,
      dpi = 300
    )
  }
}

# ------------------------------------------------------------
# 4. DESCRIPTIVE OUTCOME PREVALENCE
# ------------------------------------------------------------

# Use completed dataset #1.
# This matches Table 1C.
#
# The prevalence estimates are survey-weighted,
# but are not pooled across imputations.

df <- imputed[[1]]

design <- svydesign(
  ids = ~psu_year,
  strata = ~strata_year,
  weights = ~weight_3yr,
  data = df,
  nest = TRUE
)

outcomes <- c(
  health = "poor_general_health",
  mental = "poor_mental_health_14d"
)

prevalence_list <- list()

for (nm in names(outcomes)) {
  
  variable <- outcomes[[nm]]
  
  # Restrict to respondents with observed outcomes.
  
  valid <- !is.na(
    design$variables[[variable]]
  ) &
    !is.na(
      design$variables$employment_income
    )
  
  design_sub <- subset(
    design,
    valid
  )
  
  estimates <- svyby(
    formula = as.formula(
      paste0("~", variable)
    ),
    by = ~employment_income,
    design = design_sub,
    FUN = svymean,
    na.rm = TRUE,
    vartype = "ci",
    keep.names = FALSE
  )
  
  prevalence_list[[nm]] <- tibble(
    outcome = nm,
    exposure = as.character(
      estimates$employment_income
    ),
    prevalence = estimates[[variable]] * 100
  )
}

prevalence_data <- bind_rows(
  prevalence_list
) %>%
  mutate(
    outcome = factor(
      outcome,
      levels = names(outcome_labels),
      labels = unname(outcome_labels)
    )
  )

write.csv(
  prevalence_data,
  "results/figures/descriptive_prevalence.csv",
  row.names = FALSE
)

prevalence_plot <- ggplot(
  prevalence_data,
  aes(
    x = exposure,
    y = prevalence
  )
) +
  geom_col(fill = "steelblue") +
  facet_wrap(
    ~outcome,
    scales = "free_y"
  ) +
  labs(
    title = "Health Outcomes by Employment-Income Group",
    subtitle = "Survey-weighted, completed dataset #1",
    x = NULL,
    y = "Weighted prevalence (%)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

ggsave(
  "results/figures/descriptive_prevalence.png",
  prevalence_plot,
  width = 14,
  height = 9,
  dpi = 300
)

# ------------------------------------------------------------
# 5. EFFECT-MODIFICATION FOREST PLOTS
# ------------------------------------------------------------

stratified <- effect$stratified_table

for (modifier_name in unique(stratified$modifier)) {
  
  for (outcome_name in unique(stratified$outcome)) {
    
    for (model_name in unique(stratified$model)) {
      
      plot_data <- stratified %>%
        filter(
          modifier == modifier_name,
          outcome == outcome_name,
          model == model_name,
          is.finite(PR),
          is.finite(CI_low),
          is.finite(CI_high),
          CI_low > 0
        )
      
      if (nrow(plot_data) == 0) next
      
      plot_data <- plot_data %>%
        mutate(
          exposure = factor(
            exposure,
            levels = rev(group_order)
          )
        )
      
      p <- ggplot(
        plot_data,
        aes(
          x = PR,
          y = exposure,
          color = stratum
        )
      ) +
        geom_vline(
          xintercept = 1,
          linetype = "dashed",
          color = "gray50"
        ) +
        geom_errorbar(
          aes(
            xmin = CI_low,
            xmax = CI_high
          ),
          orientation = "y",
          position = position_dodge(width = 0.6),
          width = 0.3
        ) +
        geom_point(
          position = position_dodge(width = 0.6),
          size = 2.5
        ) +
        scale_x_log10() +
        labs(
          title = paste(
            outcome_name,
            "by",
            modifier_name
          ),
          subtitle = paste(
            model_name,
            "| Reference: High-income wage workers"
          ),
          x = "Prevalence Ratio (log scale)",
          y = NULL,
          color = modifier_name
        ) +
        theme_minimal(base_size = 12)
      
      filename <- paste0(
        "results/figures/effect_",
        outcome_name,
        "_",
        tolower(modifier_name),
        "_",
        model_name,
        ".png"
      )
      
      ggsave(
        filename,
        p,
        width = 10,
        height = 6,
        dpi = 300
      )
    }
  }
}

message("All figures saved.")