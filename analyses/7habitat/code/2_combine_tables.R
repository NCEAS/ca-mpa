# Cori Lopazanski
# August 2024

# About ------------------------------------------------------------------------------------

# Merge the species, habitat, and monitoring tables into one df for models

# Export to both the main LTM directory and to the local repository

# Setup -------------------------------------------------------------------------------------------------------------------------
library(tidyverse) 
library(gt)
library(purrr)

rm(list = ls())

# Directories
ltm.dir <- "/home/shares/ca-mpa/data/sync-data/monitoring/processed_data/update_2024/2025"
sp.dir <- "/home/shares/ca-mpa/data/sync-data/species_traits/processed"
int.dir <- "~/ca-mpa/analyses/7habitat/intermediate_data"
kw.dir <- "/home/shares/ca-mpa/data/sync-data/kelpwatch/2024/processed"
out.dir <- "analyses/7habitat/output"

# Read Data --------------------------------------------------------------------------------------------------------------------
# Area of each habitat by buffer (across all depths)
habitat_combined <- readRDS(file.path(int.dir, "habitat_buffers_by_site_combined_v3.Rds")) 

# Annual kelp canopy cover
habitat_kelp <- readRDS(file.path(kw.dir, "kelp_site_buffers.Rds")) %>% 
  dplyr::select(-habitat) %>% 
  distinct() %>% 
  mutate(year = as.numeric(year))


# Kelp -------------------------------------------------------------------------------------------------------------------

kelp_raw <- readRDS(file.path(ltm.dir, "kelp_biomass_subset.Rds")) 

kelp <- kelp_raw %>%
  left_join(habitat_combined, by = c("site", "site_type")) %>% 
  left_join(habitat_kelp, by = c("year", "site", "site_type")) 

# Export 
saveRDS(kelp, file.path(ltm.dir, "combine_tables/kelp_full.Rds")) 
saveRDS(kelp, file.path(out.dir, "combine_tables/kelp_full.Rds")) 


# Rock (CCFRP) ----------------------------------------------------------------------------------------------
rock_raw <- readRDS(file.path(ltm.dir, "rock_biomass_subset.Rds")) 

rock <- rock_raw %>% 
  left_join(habitat_combined) %>% 
  left_join(habitat_kelp, by = c("year", "site", "site_type"))

saveRDS(rock, file.path(ltm.dir, "combine_tables/ccfrp_full.Rds")) 
saveRDS(rock, file.path(out.dir, "combine_tables/ccfrp_full.Rds")) 



# Surf zone (seines) ----------------------------------------------------------------------------------------------
surf_raw <- readRDS(file.path(ltm.dir, "surf_biomass_subset.Rds")) 

surf <- surf_raw %>% 
  left_join(habitat_combined) %>% 
  left_join(habitat_kelp, by = c("year", "site", "site_type")) 

saveRDS(surf, file.path(ltm.dir, "combine_tables/surf_full.Rds")) 
saveRDS(surf, file.path(out.dir, "combine_tables/surf_full.Rds")) 

