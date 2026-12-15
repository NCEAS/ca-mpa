# Run Habitat Models
# Cori Lopazanski
# Jan 2025

# This script will fit the rocky reef models.

library(tidyverse)
library(lme4)
library(MuMIn)
library(dplyr)
library(purrr)
library(gt)
library(lmerTest)

rm(list = ls())
gc()

source("analyses/7habitat/code/helper_functions.R") 
source("analyses/7habitat/code/3_prep_focal_data.R")  
source("analyses/7habitat/code/5_scale_selection.R") 
source("analyses/7habitat/code/fit_focal_models.R")

# Read Data --------------------------------------------------------------------
int.dir <- "analyses/7habitat/output/combine_tables"
out.dir <- "analyses/7habitat/output/focal"
fig.dir <- "analyses/7habitat/figures"
habitat <- "rock"

data_rock <- readRDS(file.path(int.dir, "ccfrp_trimmed.Rds")) %>% 
  mutate(site_type = factor(site_type, levels = c("Reference", "MPA"))) %>% 
  dplyr::select(year:affiliated_mpa, size_km2,  age_at_survey,
                species_code:target_status, assemblage_new, weight_kg,
                starts_with("hard"), starts_with("kelp"), starts_with("depth"),
                starts_with("tri"), starts_with("slope"), starts_with("relief")) %>% 
  select(-kelp_annual_25)

# Define predictors and scales
pred_rock <- data.frame(predictor = grep("^(hard|kelp|depth|tri|slope|relief)", names(data_rock),  value = TRUE)) %>%  
  mutate(scale = sub("_", "", str_sub(predictor, -3, -1))) %>% 
  # Drop TRI because correlated with CV, drop depth SD because redundant with slope SD and depth CV:
  filter(!str_detect(predictor, "tri"))  %>% 
  filter(!str_detect(predictor, "slope_mean|depth_sd")) %>% 
  # Reduce number of scales (not helpful to expand)
  filter(scale %in% c(25, 50, 100, 250, 500))

# Build Data -------------------------------------------------------------------

data_sp <- prep_focal_data(
  focal_group = "targeted", 
  biomass_variable = "weight_kg",
  data = data_rock,
  regions = c("North", "Central", "N. Channel Islands", "South")
)

random_effects <- c("affiliated_mpa/site", "year")
re_string <- create_re_string(random_effects)

scale_selection <- select_scales(data_sp, 
                                 pred_list = pred_rock,
                                 "log_c_biomass", # log_c_biomass for gauss
                                 intx.terms = "", # for the interaction with the habitat variable
                                 fixed = "site_type * age_at_survey + region4",
                                 random_effects = random_effects)

scale_selection$formatted_table # inspect
# gtsave(scale_selection$formatted_table , file.path(fig.dir, paste("tableSX", habitat, re_string, "habitat_scale.png", sep = "-")))

# Extract the top scales for each habitat variable
top_scales <- scale_selection$results %>% janitor::clean_names() %>% 
  filter(delta == 0) %>% 
  pull(model)

# Fit Focal Models -------------------------------------------------------------

# Modify approach to fit one model per habitat variable (at every candidate scale),
# that tests whether it modifies the protection effect (HABITAT * site_type * age_at_survey)
# with main effects for every other habitat variable

# Define main variables included as fixed effects in each 
# (not structural complexity metrics because they are correlated; 1 at a time)
core_vars <- c("hard_bottom", "kelp_annual", "depth_mean")

# Parse random effects into formula
re_formula <- paste0("(1 | ", random_effects, ")", collapse = " + ")
re_formula

controls_all <- top_scales[str_remove(top_scales, "_\\d+$") %in% core_vars]
controls_all

##  1. Base model (no habitat): network MPA effect (concptual Fig 1A)
f_base <- as.formula(paste("log_c_biomass ~ site_type * age_at_survey + region4 +", re_formula))
m_base <- lmerTest::lmer(f_base, data = data_sp, REML = T)

## 2. Habitat as main effects only (conceptual Fig 1B)
f_main <- as.formula(paste("log_c_biomass ~ site_type * age_at_survey + region4 + ", paste(controls_all, collapse = " + "), " + ", re_formula))
m_main <- lmerTest::lmer(f_main, data = data_sp, REML = T)

## 3. Habitat modifies protection effect (conceptual Fig 1C)

focal <- fit_focal_models(data = data_sp,
                          pred_list = pred_rock,
                          top_scales = top_scales,
                          core_vars = core_vars,
                          random_effects = random_effects,
                          habitat = habitat)

focal_results <- focal$results
focal_models <- focal$models


# Network pa
network_pa <- map_dfr(list(base = m_base, main_effects = m_main), function(m) {
  cs <- coef(summary(m))["site_typeMPA:age_at_survey", ]
  r2 <- performance::r2_nakagawa(m)
  # ML refit for AICc, with bobyqa to match the focal model comparisons
  m_ml <- lme4::lmer(formula(m), data = data_sp, REML = F,
                     control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e6)))
  tibble(
    est = cs[["Estimate"]],
    se = cs[["Std. Error"]],
    df = cs[["df"]],
    p = cs[["Pr(>|t|)"]],
    aicc = AICc(m_ml),
    r2_marginal = r2$R2_marginal,
    r2_conditional = r2$R2_conditional,
    n_obs = nobs(m),
    n_sites = n_distinct(data_sp$site))
}, .id = "model") |> 
  mutate(
    eco = habitat,
    lo = est - qnorm(0.975) * se,
    hi = est + qnorm(0.975) * se,
    dAICc_vs_base = aicc - aicc[model == "base"],
    controls = c("", paste(controls_all, collapse = " + ")))

network_pa

# Save -------------------------------------------------------------------------

# Tables (stacked across ecosystems later for Table 1 and supplements)
write_csv(focal_results, file.path(out.dir, paste0("focal_estimates_", habitat, ".csv")))
write_csv(network_pa, file.path(out.dir, paste0("network_mpa_effect_", habitat, ".csv")))
write_csv(scale_selection$results %>% select(-model_obj),
          file.path(out.dir, paste0("scale_selection_", habitat, ".csv")))

# Fitted models and data (for figures)
saveRDS(list(data = data_sp,
             base = m_base,
             main = m_main,
             focal = focal_models),
        file.path(out.dir, paste0("focal_models_", habitat, ".rds")))
