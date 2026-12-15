# MPA effect with and without habitat, and at low vs. high for each habitat variable
# Cori Lopazanski
# December 2026

# About -------------------------------------------------------------------------
# The main question of this paper is how habitat might confound and/or modify the MPA effect.
# This figure displays that directly by plotting 1) the MPA effect as estimated from
# the base model that does not include habitat with 2) the MPA effect as estimated by the 
# model that includes habitat as control variables only, and 3) the MPA effect as estimated
# by models that allow each given habitat variable to influence the effect of protection.

# Idea is that this mirrors Figure 1:
# A = P * A from base model (no habitat)
# B = P * A from main-effects model (habitat as main effects)
# C = P * A * HABITAT, one row per focal habitat varaible

# Plot the MPA effect itself so that a negative P * A * HABITAT doesn't get
# interpreted as a negative MPA effect.

# Setup -------------------------------------------------------------------------

library(tidyverse)
library(lmerTest) # keep those values
library(emmeans)

rm(list = ls())
gc()

out.dir <- "analyses/7habitat/output/focal"
fig.dir <- "analyses/7habitat/figures"

my_theme <- theme_minimal(base_family = "Arial") +
  theme(plot.title = element_text(size = 10, face = "bold"),
        axis.title = element_text(size = 10),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9),
        legend.text = element_text(size = 9),
        legend.position = "top",
        strip.text = element_text(size = 10, face = "bold", hjust = 0),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing = unit(1.2, "lines"),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA))


# Read data -------------------------------------------------------------------------

# Models and data from the fit_models scripts:
rock <- readRDS(file.path(out.dir, "focal_models_rock.rds"))
kelp <- readRDS(file.path(out.dir, "focal_models_kelp.rds"))
surf <- readRDS(file.path(out.dir, "focal_models_surf.rds"))

# Store in one list to pull each by name below:
models <- list(rock = rock, kelp = kelp, surf = surf)
map(models, ~ names(.x$focal))

# Network MPA effect (P x A) from the base and main effects models, with 95% CI
network <- bind_rows(read_csv(file.path(out.dir, "network_mpa_effect_rock.csv")),
                     read_csv(file.path(out.dir, "network_mpa_effect_kelp.csv")),
                     read_csv(file.path(out.dir, "network_mpa_effect_surf.csv")))
network

# P x A x HABITAT estimates for every habitat variable and scale
estimates <- bind_rows(read_csv(file.path(out.dir, "focal_estimates_rock.csv")),
                       read_csv(file.path(out.dir, "focal_estimates_kelp.csv")),
                       read_csv(file.path(out.dir, "focal_estimates_surf.csv"))) |> 
  filter(selected_scale == T) |> # keep the selected scale only, bc others are in the models
  filter(term == "PxAxX") |> 
  select(eco, focal, variable, scale, p_adj)
estimates

# Build data ------------------------------------------------------------------------

## 1. Network MPA effect ------------------------------------------------------------

# Pull directly from model outputs
ref_rows <- network |> 
  mutate(row_label = case_when(model == "base" ~ "No habitat",
                               model == "main_effects" ~ "Habitat as main effects")) |> 
  mutate(adjusted_for = replace_na(controls, "")) |> # base model has no habitat controls
  select(eco, row_label, est, lo, hi, adjusted_for)

ref_rows

## 2. MPA effect at low and high habitat values ------------------------------------

get_mpa_effect <- function(model, data, focal) {

  # Low and high habitat: 25th and 75th percentiles of habitat values across sites
  # -- Use the model's standardized scale
  # -- Use distinct site-value combinations so sites with more surveys aren't overweighted
  # -- For kelp canopy, site will contribute each yearly value

  site_values <- data |> 
    distinct(site, value = .data[[focal]]) |> 
    pull(value)

  z_values <- as.numeric(quantile(site_values, c(0.25, 0.75)))

  # Slope of age_at_survey for each site type, at low and high habitat values
  trends <- emtrends(model,
                     specs = as.formula(paste("~ site_type |", focal)),
                     var = "age_at_survey",
                     at = setNames(list(z_values), focal),
                     data = data)
  
  # MPA minus Reference slope = MPA effect at each habitat value
  mpa_effect <- contrast(trends, method = list(`MPA - Reference` = c(-1, 1))) |> 
    confint() |> 
    as.data.frame()

  # Check make sure low comes before high before labeling:
  stopifnot(isTRUE(all.equal(mpa_effect[[focal]], z_values)))

  mpa_effect |> 
    mutate(level = c("low", "high"),
           z = .data[[focal]]) |> 
      select(level, z, est = estimate, se = SE, lo = lower.CL, hi = upper.CL)

}

# Apply to each focal model (so one row = one ecosystem x habitat varaible)
cond_rows <- map_dfr(1:nrow(estimates), function(i){

  eco <- estimates$eco[i]
  focal <- estimates$focal[i]

  get_mpa_effect(
    model = models[[eco]]$focal[[focal]],
    data = models[[eco]]$data,
    focal = focal) |> 
    mutate(eco = eco,
      focal = focal,
      variable = estimates$variable[i],
      scale = estimates$scale[i],
      p_adj = estimates$p_adj[i]
    )
})

## 3. Convert to per year of MPA age -----------------------------------------------

# MPA age was standardized before fitting, so P * A is per SD of age, which
# differs by ecosystem. Pull the original SD to rescale back so all of them
# are in the same units (per year)

age_sd <- tibble(eco = c("rock", "kelp", "surf"),
  age_sd_years = c(attr(rock$data$age_at_survey, "scaled:scale"),
                   attr(kelp$data$age_at_survey, "scaled:scale"),
                   attr(surf$data$age_at_survey, "scaled:scale")))

age_sd

## 4. Combine the base, main, and conditional rows
mpa_effect <- bind_rows(ref_rows, cond_rows) |> 
  left_join(age_sd, by = "eco") |> 
  mutate(est_year = est/ age_sd_years,
        lo_year = lo / age_sd_years,
        hi_year = hi / age_sd_years)

mpa_effect

## 4. Build the dang plot girl ------------------------------------------------------

# Labels for each of the habitat variables
var_labels <- c(hard_bottom = "Hard bottom",
                soft_bottom = "Soft bottom",
                kelp_annual = "Kelp canopy",
                aquatic_vegetation_bed = "Max biotic extent",
                depth_mean = "Depth mean",
                depth_cv = "Depth CV",
                slope_sd = "Slope SD",
                relief = "Vertical relief")

eco_labels <- c(rock = "Shallow reef", kelp = "Kelp forest", surf = "Surf zone")

level_labels <- c(low = "Low habitat (25th percentile)",
                  high = "High habitat (75th percentile)")

# Configure habitat labels to plot with the scale
cond_plot <- mpa_effect |> 
  filter(!is.na(focal)) |> 
  mutate(row_label = paste0(var_labels[variable], " (", scale, " m)")) |> 
  mutate(sig = p_adj < 0.05) |>  # for darkened segmenet when the term is significant
  mutate(level_label = factor(level_labels[level], levels = level_labels)) # low listed first

# Reference rows
ref_plot <- mpa_effect |> 
  filter(is.na(focal))

# Order rows from bottom up so they will plot correctly
habitat_rows <- cond_plot |> 
  distinct(variable, row_label) |> 
  arrange(desc(match(variable, names(var_labels)))) |> 
  pull(row_label) |> 
  unique()

row_levels <- c(habitat_rows, "Habitat as main effects", "No habitat")
row_levels

# Apply the row and panel order to both sets
cond_plot <- cond_plot |> 
  mutate(row_label = factor(row_label, levels = row_levels),
         eco_label = factor(eco_labels[eco], levels = eco_labels))

ref_plot <- ref_plot |> 
  mutate(row_label = factor(row_label, levels = row_levels),
         eco_label = factor(eco_labels[eco], levels = eco_labels))

# Add the details for the grey 95% CI of the network-wide MPA effect w/out habitat
band <- ref_plot |> filter(row_label == "No habitat")

# Add segments joining the low-high points in each habitat row
seg <- cond_plot |> 
  select(eco_label, row_label, level, est_year, sig) |> 
  pivot_wider(names_from = level, values_from = est_year)
seg

# Every row in each panel to fix row order within each panel
all_rows <- bind_rows(cond_plot |> distinct(eco_label, row_label),
                      ref_plot |> distinct(eco_label, row_label))

fig3 <- ggplot() +
  # Blank layer will place every row in its specified order
  geom_blank(data = all_rows, aes(y = row_label)) +
  # Grey band: 95% conf of the MPA effect without habitat
  geom_rect(data = band, aes(xmin = lo_year, xmax = hi_year, ymin = -Inf, ymax = Inf), fill = "#e9e9e9") +
  # Dashed line
  geom_vline(xintercept = 0, color = "#555555", linewidth = 0.5, linetype = "dashed") +
  # Rows A and B: grey diamonds with 95% CI
  geom_errorbar(data = ref_plot, aes(y = row_label, xmin = lo_year, xmax = hi_year),
                width = 0, orientation = "y", color = "#555555", linewidth = 0.6) +
  geom_point(data = ref_plot, aes(y = row_label, x = est_year),
             shape = 23, fill = "#555555", color = "#555555", size = 2.8) +
  # Rows C: segment from low to high (dark and thick when P x A x X is significant)
  geom_segment(data = seg, aes(y = row_label, yend = row_label, x = low, xend = high,
                               linewidth = sig, color = sig)) +
  # Rows C: 95% CI for each point, nudged just below (low) and above (high) the row so they don't overlap
  geom_errorbar(data = cond_plot %>% filter(level == "low"), aes(y = row_label, xmin = lo_year, xmax = hi_year),
                width = 0, orientation = "y", color = "#9ec5f2", linewidth = 0.5,
                position = position_nudge(y = -0.11)) +
  geom_errorbar(data = cond_plot %>% filter(level == "high"), aes(y = row_label, xmin = lo_year, xmax = hi_year),
                width = 0, orientation = "y", color = "#1d4f91", linewidth = 0.5,
                position = position_nudge(y = 0.11)) +
  # Rows C: low (light) and high (dark) habitat points
  geom_point(data = cond_plot, aes(y = row_label, x = est_year, fill = level_label),
             shape = 21, color = "#1d4f91", size = 2.8, stroke = 0.6) +
  scale_color_manual(values = c(`TRUE` = "#1d4f91", `FALSE` = "#c9c9c9"), guide = "none") +
  scale_linewidth_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.8), guide = "none") +
  scale_fill_manual(values = c("#9ec5f2", "#1d4f91"), name = NULL) +
  # Fewer x breaks so the narrow kelp panel's tick labels don't run together
  scale_x_continuous(n.breaks = 4) +
  # One panel per ecosystem; free x because the MPA effect differs in size across ecosystems
  facet_wrap(~ eco_label, scales = "free", nrow = 1) +
  labs(x = "MPA effect: divergence of MPA vs Reference log biomass per year of MPA age (P x A)",
       y = NULL) +
  my_theme

fig3
