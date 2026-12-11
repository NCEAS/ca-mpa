# Prep focal dataset for models
# Cori Lopazanski
# March 2025

# This splits the data prep and the modeling piece into two parts

prep_focal_data <- function(focal_group, biomass_variable, data, regions){
  
  print(paste("Starting:", focal_group))
  
  ## 1. Process Data -----------------------------------------------------------------------------
  
  # Filter to the groups interest, convert RE to factors
  data1 <- data %>%
    group_by(year, site, site_type, bioregion, region4, affiliated_mpa, size_km2, age_at_survey,
             target_status, across(matches("^hard|soft|depth|kelp|aquatic|tri|slope|relief"))) %>%
    summarize(biomass = sum(!!sym(biomass_variable), na.rm = T), .groups = 'drop') %>%
    filter(target_status == str_to_sentence(focal_group))
  
  # Scale the static variables at the site-level (e.g. don't weight based on obs. frequency)
  site_static <- data1 %>% 
    distinct(site, across(all_of(grep("^hard|soft|depth|aquatic|tri|slope|relief", names(.), value = TRUE)))) %>%
    mutate_at(vars(grep("^hard|soft|depth|aquatic|tri|slope|relief", names(.), value = TRUE)), scale)
  
  data2 <- data1 %>%
    mutate(year = as.factor(year),
           bioregion = as.factor(bioregion),
           region4 = as.factor(region4),
           affiliated_mpa = as.factor(affiliated_mpa)) %>% 
    # Drop un-scaled static variables
    dplyr::select(!all_of(c(grep("^hard|soft|depth|aquatic|tri|slope|relief", names(.), value = TRUE)))) %>% 
    # Join the scaled static variables
    left_join(site_static, by = "site") %>% 
    # Keep MPA age in years before scaling 
    mutate(mpa_age_years = age_at_survey) %>%
    # Scale age
    mutate_at(vars(grep("^age|size", names(.), value = TRUE)), scale) %>% 
    # Scale the kelp within each year (so it's relative to the annual average instead of across all years)
    group_by(year) %>%
    mutate_at(vars(grep("^kelp", names(.), value = TRUE)), scale) %>% ungroup() %>% 
    mutate(site = as.factor(site))
  
  # Save final output for the model
  data_sp <- data2
  rm(data1, data2)
  
  # Add a small constant, defined as the minimum value for that species
  const <- if_else(min(data_sp$biomass) > 0, 0, min(data_sp$biomass[data_sp$biomass > 0]/2, na.rm = TRUE))
  data_sp <- data_sp %>% 
    mutate(c_biomass = biomass + const,
           log_c_biomass = log(biomass + const))
  
  print("  Data prep complete.")
  return(data_sp)
  
  
}
