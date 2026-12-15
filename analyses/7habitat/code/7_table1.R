# Table 1: MPA Effects Details
# Cori Lopazanski
# December 2026

# Setup ------------------------------------------------------------------------

library(tidyverse)
library(lmerTest)
library(MuMIn)
library(gt)
library(performance)

rm(list = ls())
gc()

out.dir <- "analyses/7habitat/output/focal"
fig.dir <- "~/ca-mpa/analyses/7habitat/figures"


# Read data ---------------------------------------------------------------------

# Models and data
rock <- readRDS(file.path(out.dir, "focal_models_rock.rds"))
kelp <- readRDS(file.path(out.dir, "focal_models_kelp.rds"))
surf <- readRDS(file.path(out.dir, "focal_models_surf.rds"))

models <- list(rock = rock, kelp = kelp, surf = surf)

# Network effect
network <- bind_rows(read_csv(file.path(out.dir, "network_mpa_effect_rock.csv")),
                     read_csv(file.path(out.dir, "network_mpa_effect_kelp.csv")),
                     read_csv(file.path(out.dir, "network_mpa_effect_surf.csv")))
network

# Habitat effect from the top scales
estimates <- bind_rows(read_csv(file.path(out.dir, "focal_estimates_rock.csv")),
                       read_csv(file.path(out.dir, "focal_estimates_kelp.csv")),
                       read_csv(file.path(out.dir, "focal_estimates_surf.csv"))) |>
  filter(selected_scale == T) |>
  filter(term == "PxAxX")
estimates

# Age scaling
# MPA age was standardized before fitting, so P * A is per SD of age, which
# differs by ecosystem. Pull the original SD to rescale back so all of them
# are in the same units (per year)

age_sd <- tibble(eco = c("rock", "kelp", "surf"),
  age_sd_years = c(attr(rock$data$age_at_survey, "scaled:scale"),
                   attr(kelp$data$age_at_survey, "scaled:scale"),
                   attr(surf$data$age_at_survey, "scaled:scale")))

age_sd

# Build ---------------------------------------------------------------------

var_labels <- c(hard_bottom = "Hard bottom",
                soft_bottom = "Soft bottom",
                kelp_annual = "Kelp canopy",
                aquatic_vegetation_bed = "Max biotic extent",
                depth_mean = "Depth mean",
                depth_cv = "Depth CV",
                slope_sd = "Slope SD",
                relief = "Vertical relief")


ref_rows <- network |> 
  mutate(row_label = case_when(
    model == "base" ~ "No habitat",
    model == "main_effects" ~ "Habitat as main effects"),
    term = "PxA") |>
  select(eco, row_label, term, est, lo, hi, p, r2_marginal, r2_conditional)
 
cond_rows <- estimates |> 
  mutate(
    row_label = paste0(var_labels[variable], " (", scale, " m)"),
    order = match(variable, names(var_labels))) |> 
  select(eco, row_label, order, term, est, lo, hi, p = p_adj, r2_marginal, r2_conditional)

cond_rows

fmt_p <- function(p) {if_else(p < 0.001, "<0.001", sprintf("%.3f", p))}

table_data <- bind_rows(ref_rows, cond_rows) |> 
  left_join(age_sd, by = "eco") |> 
  mutate(across(c(est, lo, hi), ~ .x/age_sd_years)) |> 
  mutate(order = replace_na(order, 0)) |> 
  mutate(eco = factor(eco, levels = c("rock", "kelp", "surf"))) |> 
  mutate(eco_label = case_when(eco == "rock" ~ "Shallow reef",
                               eco == "kelp" ~ "Kelp forest",
                               eco == "surf" ~ "Surf zone")) |> 
  arrange(eco, order, desc(row_label == "No habitat")) |> 
  mutate(estimate = sprintf("%.3f [%.3f, %.3f]", est, lo, hi),
         pa_est = if_else(term == "PxA", estimate, NA),
         pa_p = if_else(term == "PxA", fmt_p(p), NA),
         pax_est = if_else(term == "PxAxX", estimate, NA),
         pax_q = if_else(term == "PxAxX", fmt_p(p), NA),
         sig = term == "PxAxX" & p < 0.05) |> 
  select(eco_label, row_label, pa_est, pa_p, pax_est, pax_q, r2_marginal, r2_conditional, sig)



table1 <- table_data |> 
  gt(groupname_col = "eco_label", rowname_col = "row_label") |> 
  cols_label(pa_est = "MPA effect (P × A) [95% CI]",
             pa_p = "p",
             pax_est = "P × A × Habitat [95% CI]",
             pax_q = "q",
             r2_marginal = html("Marginal R&sup2;"),
             r2_conditional = html("Conditional R&sup2;")) |>
  fmt_number(columns = c(r2_marginal, r2_conditional), decimals = 3) |>
  sub_missing(columns = everything(), missing_text = "") |>
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_body(columns = c(pax_est, pax_q), rows = sig)) |>
  cols_hide(sig) |>
  tab_options(table.font.names = "Times New Roman",
              table.font.size = px(12),
              data_row.padding = px(4),
              row_group.padding = px(6),
              table.width = pct(100)) |>
  tab_style(style = cell_text(weight = "bold"),
            locations = list(cells_column_labels(), cells_row_groups()))

table1
