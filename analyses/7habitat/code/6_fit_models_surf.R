# Run Habitat Models
# Cori Lopazanski
# Jan 2025

# This script will fit the surf zone models.

library(tidyverse)
library(lme4)
library(MuMIn)
library(lmerTest)
library(gt)

rm(list = ls())
gc()

source("analyses/7habitat/code/helper_functions.R") 
source("analyses/7habitat/code/5_scale_selection.R") 
source("analyses/7habitat/code/3_prep_focal_data.R")  
source("analyses/7habitat/code/fit_focal_models.R")


# Read Data --------------------------------------------------------------------
int.dir <- "analyses/7habitat/output/combine_tables"
out.dir <- "analyses/7habitat/output/focal"
fig.dir <- "~/ca-mpa/analyses/7habitat/figures"
habitat <- "surf"

# Define subset for modeling (reduced number of columns)
data_surf <- readRDS(file.path(int.dir, "surf_trimmed.Rds")) %>% 
  mutate(site_type = factor(site_type, levels = c("Reference", "MPA"))) %>% 
  dplyr::select(year:affiliated_mpa, size_km2, age_at_survey,species_code:target_status, 
                assemblage_new, weight_kg, count, kg_per_haul, 
                starts_with("hard"), starts_with("soft"), starts_with("kelp"),starts_with("aquatic"), starts_with("depth"),
                starts_with("tri"), starts_with("slope"), starts_with("relief")) %>% 
  filter(!affiliated_mpa == "ten mile smr")

# Define predictors and scales
pred_surf <- data.frame(predictor = grep("^(hard|soft|kelp|depth|aquatic_vegetation|tri|slope|relief)", names(data_surf),  value = TRUE)) %>%  
  mutate(scale = sub("_", "", str_sub(predictor, -3, -1))) %>% 
  filter(!predictor %in% c("kelp_annual_25", "kelp_annual_50", "kelp_annual_100", # these have many NAs 
                           "hard_bottom_25", # NAs and zeroes
                           "relief_25", "relief_50")) %>% # not enough variability at these scales
  filter(!str_detect(predictor, "tri|slope_mean|depth_sd")) %>% # not included in latest version
  # Reduce number of scales (not helpful to expand)
  filter(scale %in% c(25, 50, 100, 250, 500))

# Build Data --------------------------------------------------------------------------

data_sp <- prep_focal_data(
  focal_group = "targeted", 
  biomass_variable = "kg_per_haul",
  data = data_surf,
  regions = c("North", "Central", "N. Channel Islands", "South")
)

random_effects <- c("affiliated_mpa")
re_string <- create_re_string(random_effects)

scale_selection <- select_scales(data_sp, 
                                 pred_list = pred_surf,
                                 "log_c_biomass", 
                                 intx.terms = "", 
                                 fixed = "site_type * age_at_survey + region4",
                                 random_effects = random_effects)

scale_selection$formatted_table
# gtsave(scale_selection$formatted_table, file.path(fig.dir, paste("tableSX", habitat, re_string, "habitat-scale.png", sep = "-")))

# Extract top scales
top_scales <- scale_selection$results %>% janitor::clean_names() %>% 
  filter(delta == 0) %>% 
  pull(model)

# Fit Focal Models -------------------------------------------------------------

# Modify approach to fit one model per habitat variable (at every candidate scale),
# that tests whether it modifies the protection effect (HABITAT * site_type * age_at_survey)
# with main effects for every other habitat variable

# Define main variables included as fixed effects in each 
# (not structural complexity metrics because they are correlated; 1 at a time)
core_vars <- c("soft_bottom", "kelp_annual", "depth_mean", "aquatic_vegetation_bed")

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
                          pred_list = pred_surf,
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



