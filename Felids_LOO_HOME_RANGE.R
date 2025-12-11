# LOO Sensitivity analysis HR dataset felids

# quick data read
setwd("C:/Users/Microsoft/Desktop/data_and_codes_HRfelids")
library(openxlsx)
library(dplyr)
library(lmerTest)
library(glmmTMB)
library(DHARMa)
library(MuMIn)
library(ggplot2)
library(car)
library(corrplot)
library(ggeffects)
library(tidyr) 
library(stringr)
HR_WHOLE.adult_scaled<-read.xlsx("Felids_home_range_data_species_2025_05_02.xlsx")

# best model

best.glmm_gamma <- glmmTMB(
  formula = hr ~ (1|Species/ID)+(1|Study_ID)
  +(0+ele|Species)
  +(0+npp|Species)
  +(0+cr|Species)
  +(0+ps|Species)
  +(0+log_nloc|Species)
  +(0+cr:log_abm_sex|Species)
  +(0+ps:log_abm_sex|Species)
  +(0+fr|Species)
  +ele
  +npp
  +cr
  +cr:log_abm_sex
  +ps
  +ps:log_abm_sex
  +fr
  +Sex
  +log_abm_sex
  +hrm
  +log_nloc,
  data = HR_WHOLE.adult_scaled,
  na.action = na.fail,
  family = Gamma(link = log)
)
summary(best.glmm_gamma)

# Sensitivity analysis, removing one species at a time

# "before removal" stats
full_coef <- as.data.frame(summary(best.glmm_gamma)$coefficients$cond)
full_coef$Predictor <- rownames(full_coef)
full_coef <- full_coef %>%
  rename(Estimate_before = Estimate,
         Std_Error_before = `Std. Error`,
         Pr_before = `Pr(>|z|)`) %>%
  mutate(
    sig_p05_before = ifelse(Pr_before < 0.05, "TRUE", "FALSE"),
    sig_p10_before = ifelse(Pr_before < 0.10, "TRUE", "FALSE"),
    sign_before = sign(Estimate_before)  
  ) %>%
  dplyr::select(Predictor, Estimate_before, Std_Error_before, Pr_before, sig_p05_before, sig_p10_before, sign_before)

# List of species to remove
species_list <- unique(HR_WHOLE.adult_scaled$Species)

results_list <- list()
convergence_summary <- data.frame()

for (sp in species_list) {
  n_removed <- sum(HR_WHOLE.adult_scaled$Species == sp)
  data_subset <- subset(HR_WHOLE.adult_scaled, Species != sp)
  
  # store warning messages
  warnings_msgs <- character(0)
  
  model <- withCallingHandlers(
    tryCatch(
      {
        glmmTMB(
          formula = hr ~ (1|Species/ID) + (1|Study_ID)
          + (0 + ele | Species)
          + (0 + npp | Species)
          + (0 + cr | Species)
          + (0 + ps | Species)
          + (0 + log_nloc | Species)
          + (0 + cr:log_abm_sex | Species)
          + (0 + ps:log_abm_sex | Species)
          + (0 + fr | Species)
          + ele + npp + cr + cr:log_abm_sex
          + ps + ps:log_abm_sex + fr + Sex
          + log_abm_sex + hrm + log_nloc,
          data = data_subset,
          na.action = na.fail,
          family = Gamma(link = "log")
        )
      },
      error = function(e) {
        message(paste("Model failed for", sp))
        return(NULL)
      }
    ),
    warning = function(w) {
      warnings_msgs <<- c(warnings_msgs, w$message)
    }
  )
  
  # If model fit successful
  if (!is.null(model)) {
    # Check if any warning message contains "Model convergence problem"
    has_conv_problem <- any(grepl("Model convergence problem", warnings_msgs))
    
    converged <- !has_conv_problem
    
    convergence_summary <- rbind(
      convergence_summary,
      data.frame(
        Species_removed = sp,
        Converged = converged,
        Records_removed = n_removed
      )
    )
    
    # Extract coefficients after removal
    coef_table <- as.data.frame(summary(model)$coefficients$cond)
    coef_table$Predictor <- rownames(coef_table)
    coef_table$Std_Error_after <- coef_table$`Std. Error` 
    coef_table$sig_p05_after <- ifelse(coef_table$`Pr(>|z|)` < 0.05, "TRUE", "FALSE")
    coef_table$sig_p10_after <- ifelse(coef_table$`Pr(>|z|)` < 0.10, "TRUE", "FALSE")
    coef_table$sign_after <- sign(coef_table$Estimate)
    coef_table$Species_removed <- sp
    coef_table$Records_removed <- n_removed
    coef_table$Converged <- converged
    
    # Join with full model estimates by Predictor
    
    coef_compare <- merge(coef_table, full_coef, by = "Predictor", all.x = TRUE) %>%
      mutate(
        p_value_before = Pr_before,
        p_value_after  = `Pr(>|z|)`,
        Estimate_before = Estimate_before,
        Estimate_after  = Estimate,
        sign_before     = sign(Estimate_before),  # from full model
        sign_after      = sign(Estimate_after)    # from loo model
      )
    
    results_list[[sp]] <- coef_compare
  } else {
    convergence_summary <- rbind(
      convergence_summary,
      data.frame(
        Species_removed = sp,
        Converged = FALSE,
        Records_removed = n_removed
      )
    )
  }
}



# Combine  coeff tables
loo_models_df <- do.call(rbind, results_list)

# Filter for converged models
loo_models_df_filtered <- loo_models_df %>% filter(Converged)

loo_models_df_filtered <- loo_models_df_filtered %>%
  mutate(
    pvalue_sensitivity = case_when(
      # Full model significant at 5%
      sig_p05_before == TRUE & sig_p05_after == TRUE ~ "Same",
      sig_p05_before == TRUE & sig_p05_after == FALSE & sig_p10_after == TRUE ~ "Almost",
      sig_p05_before == TRUE & sig_p10_after == FALSE ~ "Different",
      
      # Full model significant only at 10% (not 5%)
      sig_p05_before == FALSE & sig_p10_before == TRUE & sig_p05_after == TRUE ~ "Almost",
      sig_p05_before == FALSE & sig_p10_before == TRUE & sig_p10_after == TRUE & sig_p05_after == FALSE ~ "Same",
      sig_p05_before == FALSE & sig_p10_before == TRUE & sig_p10_after == FALSE ~ "Different",
      
      # Full model not significant at 10% 
      sig_p10_before == FALSE & sig_p10_after == TRUE ~ "Different",
      sig_p10_before == FALSE & sig_p10_after == FALSE ~ "Same",
      
      TRUE ~ NA_character_  
    )
  )

loo_models_df_filtered <- loo_models_df_filtered %>%
  mutate(
    sign_match = case_when(
      (pvalue_sensitivity %in% c("Same", "Almost")) & (sig_p10_before == TRUE) ~ (sign_before == sign_after),
      TRUE ~ NA
    )
  )


loo_models_df_filtered <- loo_models_df_filtered %>%
  mutate(
    CI_lower_before = Estimate_before - 1.96 * Std_Error_before,
    CI_upper_before = Estimate_before + 1.96 * Std_Error_before,
    CI_lower_after  = Estimate_after  - 1.96 * Std_Error_after,
    CI_upper_after  = Estimate_after  + 1.96 * Std_Error_after,
    CI_overlap = case_when(
      sig_p10_before == TRUE & 
        pvalue_sensitivity %in% c("Same", "Almost") & 
        sign_match == TRUE ~ (CI_lower_after <= CI_upper_before) & (CI_upper_after >= CI_lower_before),
      TRUE ~ NA
    )
  )


loo_models_df_filtered <- loo_models_df_filtered %>%
  
  mutate(
    sensitivity_summary = case_when(
      sig_p10_before == TRUE & 
        pvalue_sensitivity == "Same" & 
        sign_match == TRUE & 
        CI_overlap == TRUE ~ "Same",
      
      sig_p10_before == TRUE & 
        pvalue_sensitivity == "Almost" & 
        sign_match == TRUE & 
        CI_overlap == TRUE ~ "Almost",
      
      sig_p10_before == FALSE & 
        pvalue_sensitivity == "Same" & 
        is.na(sign_match) & 
        is.na(CI_overlap) ~ "Same (not significant)",
      
      sig_p10_before == TRUE & 
        pvalue_sensitivity %in% c("Same", "Almost") & 
        (sign_match == FALSE | CI_overlap == FALSE) ~ "Different",
      
      pvalue_sensitivity == "Different" ~ "Different",
      
      TRUE ~ NA_character_
    )
  )
species_sensitivity_summary <- loo_models_df_filtered %>%
  group_by(Species_removed) %>%
  summarise(
    n_total = n(),
    n_same = sum(sensitivity_summary %in% c("Same", "Same (not significant)"), na.rm = TRUE),
    n_almost = sum(sensitivity_summary == "Almost", na.rm = TRUE),
    n_different = sum(sensitivity_summary == "Different", na.rm = TRUE),
    species_sensitivity_summary = case_when(
      n_different > 0 ~ "Different",
      n_almost >= 2 ~ "Different",
      n_same == n_total ~ "Same",
      n_same == (n_total - 1) & n_almost == 1 ~ "Almost",
      TRUE ~ NA_character_
    ),
    .groups = "drop"
  )

# Columns common to both
common_cols <- c(
  "Species_removed",
  "Records_removed",
  "Converged",
  "Predictor",
  "Estimate_after",
  "Std_Error_after",
  "p_value_after",
  "sig_p05_after",
  "sig_p10_after",
  "sign_after",
  "Estimate_before",
  "Std_Error_before",
  "p_value_before",
  "sig_p05_before",
  "sig_p10_before",
  "sign_before"
)

# New columns present only in loo_models_df_filtered
new_cols <- setdiff(names(loo_models_df_filtered), common_cols)

# Join to add new columns 
loo_models_df_final <- loo_models_df %>%
  left_join(
    loo_models_df_filtered %>% select(all_of(common_cols), all_of(new_cols)),
    by = common_cols
  )

loo_models_df_final <- loo_models_df_final %>%
  select(
    Species_removed,
    Records_removed,
    Converged,
    Predictor,
    Estimate_after,
    Std_Error_after,
    p_value_after,
    sig_p05_after,
    sig_p10_after,
    sign_after,
    Estimate_before,
    Std_Error_before,
    p_value_before,
    sig_p05_before,
    sig_p10_before,
    sign_before,
    pvalue_sensitivity,
    sign_match,
    CI_lower_before,
    CI_upper_before,
    CI_lower_after,
    CI_upper_after,
    CI_overlap
  )

convergence_summary <- convergence_summary %>%
  arrange(Converged)

full_summary <- convergence_summary %>%
  left_join(species_sensitivity_summary, by = "Species_removed") %>%
  arrange(Converged)

##NOTE : 5 models dont converge anymore out of 29; does not seem to be linked to nb of records bc some are very small sample size and some are bigger

# median hr size per species
library(ggtext)
non_converging_species <- convergence_summary %>%
  filter(Converged == FALSE) %>%
  pull(Species_removed)

species_order <- HR_WHOLE.adult_scaled %>%
  group_by(Species) %>%
  summarize(median_hr = median(hr, na.rm = TRUE)) %>%
  arrange(median_hr) %>%
  pull(Species)

species_labels <- ifelse(species_order %in% non_converging_species,
                         paste0("**", species_order, "**"),
                         species_order)

HR_WHOLE.adult_scaled <- HR_WHOLE.adult_scaled %>%
  mutate(Species = factor(Species, levels = species_order))

# Plot with bold species names for non-converging species
ggplot(HR_WHOLE.adult_scaled, aes(x = Species, y = hr)) +
  geom_boxplot() +
  coord_flip() +
  scale_x_discrete(labels = species_labels) + 
  labs(title = "Home Range (HR) by Species ordered by Median HR",
       x = "Species",
       y = "HR size (km²)") +
  theme_minimal() +
  theme(axis.text.y = element_markdown(size = 10))  

##NOTE : not really the most extreme values either..I dont know why they dont converge

##NOTE: 2 veryy small differences just in p value and 2 interactionS that have become significant out of 24 models that converged

##write.xlsx(loo_models_df_final, "Felids_home_range_loo_models.xlsx")

table(full_summary$species_sensitivity_summary)

##OTES: 
#almost same when removing panthera pardus : just pastures is a bit less significant with a p value 0.07 instead of less than 0.05
#almost same when removing Leopardus geoffroyi : idem pastures
#a bit different when removing panthera tigris : interaction croplands and body mass is significant now when it wasnt in the full model
#a bit different when removing Otocolobus manul : interaction ps:log_abm_sex is significant now when it wasnt in the full model
#sign matches everytime (when predictor is signficant)
#estimate in CI everytime (when predictor is signficant)