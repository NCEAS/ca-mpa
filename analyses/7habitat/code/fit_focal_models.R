# Fit the focal models for each ecosystem
# Cori Lopazanski
# December 2026

# Build focal model function -----

# Map over the predictors and fit each focal model
fit_focal_models <- function(data, pred_list, top_scales, core_vars, random_effects, habitat) {

  re_formula <- paste0("(1 | ", random_effects, ")", collapse = " + ")
  controls_all <- top_scales[str_remove(top_scales, "_\\d+$") %in% core_vars]
  f_base <- as.formula(paste("log_c_biomass ~ site_type * age_at_survey + region4 +", re_formula))

  focal_models <- list()

  focal_results <- map_dfr(pred_list$predictor, function(focal) {
    focal_var <- str_remove(focal, "_\\d+$") # drop the scale
    controls <- controls_all[str_remove(controls_all, "_\\d+$") != focal_var] # drop focal variable from controls list

    # Place some constraints for surf zone so these correlated variables are not shared
    if (focal_var == "hard_bottom") {controls <- controls[!str_detect(controls, "soft_bottom")]}
    if (focal_var == "kelp_annual") {controls <- controls[!str_detect(controls, "aquatic_vegetation")]}
    if (focal_var == "aquatic_vegetation_bed") {controls <- controls[!str_detect(controls, "kelp_annual")]}

    # Focal variable in 3-way interaction
    f_full <- as.formula(paste("log_c_biomass ~ ", focal, "* site_type * age_at_survey +", paste(c(controls, "region4", re_formula), collapse = " + ")))
    m <- lmerTest::lmer(f_full, data = data, REML = T)

    # Focal variable as main effect only (to isolate the interaction terms)
    f_xmain <- as.formula(paste("log_c_biomass ~ site_type * age_at_survey +", paste(c(focal, controls, "region4", re_formula), collapse = " + ")))

    # Same rule as scale selection: refit with bobyqa if default optimizer reports a conv problem
    msgs <- m@optinfo$conv$lme4$messages

    if (!is.null(msgs) && !any(grepl("singular", msgs))) {
      print(paste("refitting with bobyqa: ", focal))
      m <- lmerTest::lmer(f_full, data = data, REML = T, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e6)))
    }

    if (focal %in% top_scales) {focal_models[[focal]] <<- m}

    # Get AICc, R2, and fixed effects information
    aicc <- map_dbl(list(f_full, f_xmain, f_base), ~ AICc(lme4::lmer(.x, data = data, REML = F,  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e6)))))
    r2 <- performance::r2_nakagawa(m)
    cs <- coef(summary(m))

    # Name the terms
    term_of <- function(parts) {rownames(cs)[map_lgl(str_split(rownames(cs), ":"), ~ setequal(.x, parts))]}
    terms <- c(
      X = term_of(focal),
      PxX = term_of(c("site_typeMPA", focal)),
      AxX = term_of(c("age_at_survey", focal)),
      PxAxX = term_of(c("site_typeMPA", "age_at_survey", focal)),
      PxA = term_of(c("site_typeMPA", "age_at_survey"))
    )

    tibble(
      eco = habitat,
      variable = focal_var,
      scale = as.numeric(str_extract(focal, "\\d+$")),
      focal = focal,
      selected_scale = focal %in% top_scales,
      term = names(terms),
      est = cs[terms, "Estimate"],
      se = cs[terms, "Std. Error"],
      df = cs[terms, "df"],
      p = cs[terms, "Pr(>|t|)"],
      dAICc_vs_xmain = aicc[1] - aicc[2],
      dAICc_vs_base = aicc[1] - aicc[3],
      r2_marginal = r2$R2_marginal,
      r2_conditional = r2$R2_conditional,
      singular = isSingular(m),
      converged = is.null(m@optinfo$conv$lme4$messages),
      n_obs = nobs(m),
      n_sites = n_distinct(data$site),
      controls = paste(controls, collapse = " + ")
    )
  })

  # Bejamini-Hochberg correction:
  focal_results <- focal_results |>
    group_by(term, selected_scale) |>
    mutate(p_adj = if_else(selected_scale, p.adjust(p, method = "BH"), NA_real_)) |>
    ungroup() |>
    mutate(
      lo = est - qnorm(0.975) * se,
      hi = est + qnorm(0.975) * se
    )

  return(list(results = focal_results, models = focal_models))
}
