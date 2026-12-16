# Habitat-based trim
# Cori Lopazanski
# December 2026

library(tidyverse)

rm(list = ls())
gc()

out.dir <- "analyses/7habitat/output/combine_tables"
int.dir <- "analyses/7habitat/intermediate_data"


# Read the combined full dataset for each ecosystem
kelp <- readRDS(file.path(out.dir, "kelp_full.Rds")) 
rock <- readRDS(file.path(out.dir, "ccfrp_full.Rds")) 
surf <- readRDS(file.path(out.dir, "surf_full.Rds")) 

habitat_combined <- readRDS(file.path(int.dir, "habitat_buffers_by_site_combined_v3.Rds")) 


# Build function that will iteratively remove sites that exceed the threshold -------
iterative_trim <- function(dat_long, threshold) {
  
  # Calculate the range for MPA and Reference, and flag whether they are within threshold
  compute_ranges <- function(df) {
    df %>%
      group_by(site_type, habitat_var) %>%
      summarise(maxval = max(value, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(names_from = site_type, values_from = maxval) %>%
      mutate(allowed = pmin(MPA, Reference) * (1 + threshold/100)) %>%
      select(habitat_var, allowed, MPA, Reference)
  }
  
  # Identify the violations given the current allowed ranges
  check_violations <- function(df, ranges) {
    df %>%
      left_join(ranges, by = "habitat_var") %>%
      mutate(excess = value - allowed,
             pct_exceed = 100 * (value / pmin(MPA, Reference) - 1)) %>%
      filter(excess > 0)
  }
  
  # Check whether removing the most extreme site breaks MPA-REF pairings
  breaks_balance <- function(df, site_to_remove) {
    tmp <- df %>% filter(site != site_to_remove)
    tmp %>%
      group_by(affiliated_mpa, site_type) %>%
      summarise(n = n_distinct(site), .groups = "drop") %>%
      count(affiliated_mpa) %>%
      filter(n < 2) %>%
      nrow() > 0
  }
  
  # Objects to store removed rows and current working df
  removed <- tibble()
  current <- dat_long
  
  repeat {
    
    # Calculate allowed ranges with remaining sites
    ranges <- compute_ranges(current)
    
    # Identify all violating rows
    viol <- check_violations(current, ranges)
    if (nrow(viol) == 0) break
    
    # Identify most extreme remaining site
    offender <- viol %>%
      group_by(site, affiliated_mpa) %>%
      summarise(total_excess = sum(excess), .groups = "drop") %>%
      arrange(desc(total_excess)) %>%
      slice(1)
    
    # Check whether removing site breaks MPA-Ref balance
    balance_flag <- breaks_balance(current, offender$site)
    
    # Define the sites to remove this iteration
    if (balance_flag) {
      removal_sites <- current %>% filter(affiliated_mpa == offender$affiliated_mpa) %>% pull(site) %>% unique()
    } else {
      removal_sites <- offender$site
    }
    
    # Violation rows: only habitat variables that exceeded the allowed range
    det_viol <- viol %>%
      filter(site %in% removal_sites) %>%
      select(site, site_type, affiliated_mpa, habitat_var,
             value, allowed, pct_exceed) %>%
      mutate(breaks_balance = balance_flag)
    
    # Balance-breaking rows: sites that were removed only because the MPA pairing failed
    det_balance <- current %>%
      filter(site %in% removal_sites,
             !site %in% unique(det_viol$site)) %>%
      distinct(site, site_type, affiliated_mpa) %>%
      mutate(habitat_var = NA_character_,
             value = NA_real_,
             allowed = NA_real_,
             pct_exceed = NA_real_,
             breaks_balance = TRUE)
    
    # Combine both
    det <- bind_rows(det_viol, det_balance)
    
    removed <- bind_rows(removed, det)
    
    current <- current %>% filter(!(site %in% removal_sites))
  }
  
  
  list(
    removed_details = removed,
    remaining = current
  )
}

# Prepare site table for iterative trim 
kelp_sites <- kelp %>% 
  dplyr::select(habitat, site, site_type, affiliated_mpa, all_of(names(habitat_combined))) %>% distinct() %>% 
  pivot_longer(cols = hard_bottom_25:relief_500, names_to = "habitat_var", values_to = "value") %>% 
  filter(!str_detect(habitat_var, "aquatic|soft|tri|slope_mean") & !is.na(site_type)) %>% 
  select(site, site_type, affiliated_mpa, habitat_var, value) 

kelp_trim <- iterative_trim(kelp_sites, threshold = 50)

# Prepare site table for iterative trim 
rock_sites <- rock %>% 
  dplyr::select(habitat, site, site_type, affiliated_mpa, all_of(names(habitat_combined))) %>% distinct() %>% 
  pivot_longer(cols = hard_bottom_25:relief_500, names_to = "habitat_var", values_to = "value") %>% 
  filter(!str_detect(habitat_var, "aquatic|soft|tri|slope_mean") & !is.na(site_type)) %>% 
  select(site, site_type, affiliated_mpa, habitat_var, value) 

rock_trim <- iterative_trim(rock_sites, threshold = 50)


surf_sites <- surf %>% 
  dplyr::select(habitat, site, site_type, affiliated_mpa, all_of(names(habitat_combined))) %>% distinct() %>% 
  pivot_longer(cols = hard_bottom_25:relief_500, names_to = "habitat_var", values_to = "value") %>% 
  filter(!str_detect(habitat_var, "tri|slope_mean") & !is.na(site_type)) %>% 
  select(site, site_type, affiliated_mpa, habitat_var, value) 

# surf_trim <- iterative_trim(surf_sites, threshold = 30) # will break; removes all sites...

# Calculate the range for MPA and Reference, and flag whether they are within threshold
surf_ranges <- surf_sites %>%
    group_by(site_type, habitat_var) %>%
    summarise(maxval = max(value, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = site_type, values_from = maxval) %>%
    mutate(allowed = pmin(MPA, Reference) * (1 + 50/100)) %>%
    select(habitat_var, allowed, MPA, Reference) 

surf_violations <- surf_sites %>% 
  left_join(surf_ranges, by = "habitat_var") %>%
  mutate(excess = value - allowed,
         pct_exceed = 100 * (value / pmin(MPA, Reference) - 1),
         breaks_balance = NA) %>%
  filter(excess > 0) 


# Save final subsets with sites removed
kelp2 <- kelp %>% filter(site %in% kelp_trim$remaining$site)
rock2 <- rock %>% filter(site %in% rock_trim$remaining$site)
surf2 <- surf # do not remove any

# Export 
saveRDS(kelp2, file.path(ltm.dir, "combine_tables/kelp_trimmed.Rds")) 
saveRDS(surf2, file.path(ltm.dir, "combine_tables/surf_trimmed.Rds")) 
saveRDS(rock2, file.path(ltm.dir, "combine_tables/ccfrp_trimmed.Rds")) 


# Build table for sites that are removed from kelp and surf zone
kelp_removed  <- kelp_trim$removed_details %>% mutate(habitat = "Kelp forest")
surf_removed  <- surf_violations %>% mutate(habitat = "Surf zone (none removed)") %>% select(!c(MPA, Reference, excess))
rock_removed  <- rock_trim$removed_details  %>% mutate(habitat = "Shallow reef")

all_removed <- bind_rows(rock_removed, kelp_removed, surf_removed)

# Save the removed sites for supplementary table:
saveRDS(all_removed, file.path(out.dir, "trim_removed_sites.Rds"))
