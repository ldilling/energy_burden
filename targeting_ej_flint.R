### Initial RECS Cleaning and Analysis

# load packages
library(tidyverse)
library(here)
library(tidycensus)
library(sf)
library(haven)
library(survey)     
library(srvyr)    
library(pwr)
library(broom)
library(spdep)
library(gt)
library(car)
library(lmtest)
library(sandwich)
library(spatialreg)
library(spdep)
library(stargazer)
library(modelsummary)

# load data
recs_raw <- read_csv(here("Project","Data", "recs2020_public_v7 (1).csv"))

# load census api key
census_key <- c("YOUR API KEY HERE")

census_api_key(census_key, install = T, overwrite = T)

# set ACS year to 2022
acs_year <- 2022  

# ACS state and county
state_fips <- "MI"
county_fips <- "Genesee" 
               

recs_df  <- as.data.frame(recs_raw)
names(recs_df) <- tolower(names(recs_df))


# filter RECS to Michigan
recs_mi <- recs_df %>%
  filter(state_name == "Michigan")

# remove observations without heating data
recs_mi <- recs_mi %>%
  filter(fuelheat != -2)


#compile RECS heating variables
heating_vars <- c("btungsph", "btuelsph", "btulpsph", "btufosph", "btuwd")

# Check for missing heating variables in recs data in mi
existing_heat_vars <- intersect(heating_vars, names(recs_mi))


recs_mi <- recs_mi |>
  mutate(
    # Replace NAs with 0 (household doesn't use that fuel for heating)
    across(all_of(existing_heat_vars), ~ replace_na(., 0)),
    # Total heating consumption in thousand BTU
    total_heat_kbtu = rowSums(across(all_of(existing_heat_vars)), na.rm = TRUE),
    # EUI = total heating / square footage energy consuming areas
    # includes heated/cooled garages; derived number for homes and apartments
    heat_eui = total_heat_kbtu / totsqft_en,
    # Log of Heat and EUI
    ln_heat = log(total_heat_kbtu),
    ln_eui  = log(heat_eui)
  ) |>
  # Remove infinite/NA values from log transformation
  filter(is.finite(ln_heat), is.finite(ln_eui))


# create regression dummy vars
recs_mi <- recs_mi |>
  mutate(
    # Housing type dummies 
    type_mobile     = as.numeric(typehuq == 1),
    type_sfh_det    = as.numeric(typehuq == 2), # reference
    type_sfh_att    = as.numeric(typehuq == 3), 
    type_apt_2_4    = as.numeric(typehuq == 4),
    type_apt_5plus  = as.numeric(typehuq == 5),
    
    # Decade built dummies
    # 2020 RECS has codes 1-9; combine 8+9 as 2010 plus
    # 2010 plus contains year 2020
    decade_pre1950  = as.numeric(yearmaderange == 1),
    decade_1950s    = as.numeric(yearmaderange == 2),
    decade_1960s    = as.numeric(yearmaderange == 3),
    decade_1970s    = as.numeric(yearmaderange == 4),
    decade_1980s    = as.numeric(yearmaderange == 5),
    decade_1990s    = as.numeric(yearmaderange == 6),
    decade_2000s    = as.numeric(yearmaderange == 7),  # reference
    decade_2010plus = as.numeric(yearmaderange %in% c(8, 9)),
    
    # Primary heating fuel type dummies 
    fuel_natgas     = as.numeric(fuelheat == 1),  # reference
    fuel_propane    = as.numeric(fuelheat == 2),
    fuel_fueloil    = as.numeric(fuelheat == 3),
    fuel_electric   = as.numeric(fuelheat == 5),
    fuel_wood       = as.numeric(fuelheat == 7),
    fuel_other      = as.numeric(fuelheat ==99),
    
    # Tenure dummies
    # other = occupy without payment
    owner_occupied  = as.numeric(kownrent == 1),
    renter_occupied = as.numeric(kownrent ==2), # reference
    other_occupied = as.numeric(kownrent == 3)
  )


# build survey design object
recs_design <- svrepdesign(
  data            = recs_mi,
  weight          = ~nweight,
  repweights      = "nweight[1-9]+",
  type            = "JK1",
  combined.weights = TRUE,
  scale           = (60 - 1) / 60,  
  mse             = TRUE
)


###### OLS Regression Models
# Model 1: Heating Consumption -- ln(total heating kBTU)
model_heat <- svyglm(
  ln_heat ~
    type_sfh_att + type_apt_2_4 + type_apt_5plus + type_mobile +
    decade_pre1950 + decade_1950s + decade_1960s + decade_1970s +
    decade_1980s + decade_1990s + decade_2010plus +
    fuel_propane + fuel_electric + fuel_fueloil + fuel_wood +
    nhsldmem + owner_occupied + other_occupied + totrooms,
  design = recs_design
)
summary(model_heat)

# Model 2: Heating EUI -- ln(kBTU / sq ft)
model_eui <- svyglm(
  ln_eui ~
    type_sfh_att + type_apt_2_4 + type_apt_5plus + type_mobile +
    decade_pre1950 + decade_1950s + decade_1960s + decade_1970s +
    decade_1980s + decade_1990s + decade_2010plus +
    fuel_propane + fuel_electric + fuel_fueloil + fuel_wood +
    nhsldmem + owner_occupied + other_occupied + totrooms,
  design = recs_design
)
summary(model_eui)

# Extract coefficients and RMSE for small-area estimation
betas_heat <- coef(model_heat)
betas_eui  <- coef(model_eui)

# RMSE for heat and EUI model
rmse_heat <- sqrt(mean(residuals(model_heat)^2))
rmse_eui  <- sqrt(mean(residuals(model_eui)^2))

# Heating Consumption Model RMSE
rmse_heat

rmse_eui

# Create Descriptive Tables of EUI and Total Heating Expenditures
# by Race/Ethnicity and Income Categories from RECS Data

# Prepare subgroup variables
recs_mi <- recs_mi %>%
  mutate(
    # --- Race categories ---
    # Combining small groups for adequate sample sizes
    race_cat = case_when(
      householder_race == 1 ~ "White",
      householder_race == 2 ~ "Black",
      householder_race %in% c(3, 4, 5, 6) ~ "Other/Multiple",
      TRUE ~ NA_character_
    ),
    race_cat = factor(race_cat, levels = c("White", "Black", "Other/Multiple")),
    
    # --- Ethnicity ---
    hispanic_cat = case_when(
      sdescent == 1 ~ "Hispanic/Latino",
      sdescent == 0 ~ "Not Hispanic/Latino",
      TRUE ~ NA_character_
    ),
    hispanic_cat = factor(hispanic_cat,
                          levels = c("Not Hispanic/Latino", "Hispanic/Latino")),
    
    # --- Income categories ---
    # Mapped from moneypy
    # collapsing income categories from this variable
    income_cat = case_when(
      moneypy <= 6  ~ "< $19,999",           # up to $19,999
      moneypy <= 10 ~ "$20,000 - $39,999",   # $20,000-$39,999
      moneypy <= 12 ~ "$40,000 - $59,999",   # $40,000-$59,999
      moneypy <= 14 ~ "$60,000 - $99,999",   # $60,000-$99,999
      moneypy >= 15 ~ "$100,000+",           # $100,000+
      TRUE ~ NA_character_
    ),
    income_cat = factor(income_cat, levels = c(
      "< $20,000", "$20,000 - $39,999", "$40,000 - $59,999",
      "$60,000 - $99,999", "$100,000+"
    ))
  )

# fucntion to create descriptive table for a given grouping variable
# returns N unweighted, weighted values for mean, median, SD, min, and max
# for heating and EUI consumption
descriptive_table <- function(data, group_var, group_label) {
  
  group_sym <- sym(group_var)
  
  # --- Unweighted sample sizes ---
  n_table <- data %>%
    filter(!is.na(!!group_sym)) %>%
    group_by(!!group_sym) %>%
    summarize(n_unweighted = n(), .groups = "drop")
  
  # --- Survey-weighted statistics ---
  svy_data <- data %>%
    filter(!is.na(!!group_sym)) %>%
    as_survey_rep(
      weights   = nweight,
      repweights = starts_with("nweight"),
      type      = "JK1",
      scale     = (60 - 1) / 60,
      mse       = TRUE
    )
  
  stats <- svy_data %>%
    group_by(!!group_sym) %>%
    summarize(
      # EUI statistics
      eui_mean   = survey_mean(heat_eui, na.rm = TRUE),
      eui_median = survey_median(heat_eui, na.rm = TRUE),
      eui_sd     = sqrt(survey_var(heat_eui, na.rm = TRUE)),
      
      # Heating consumption statistics
      heat_mean   = survey_mean(total_heat_kbtu, na.rm = TRUE),
      heat_median = survey_median(total_heat_kbtu, na.rm = TRUE),
      heat_sd     = sqrt(survey_var(total_heat_kbtu, na.rm = TRUE)),
      
      # Square footage (for context)
      sqft_mean = survey_mean(totsqft_en, na.rm = TRUE),
      
      .groups = "drop"
    )
  
  # --- Combine ---
  result <- n_table %>%
    left_join(stats, by = group_var) %>%
    mutate(grouping = group_label) %>%
    rename(subgroup = !!group_sym)
  
  return(result)
}


# create tables

# --- Table 1: By Race ---
cat("--- TABLE 1: By Race of Householder ---\n\n")
table_race <- descriptive_table(recs_mi, "race_cat", "Race")

table_race %>%
  select(subgroup, n_unweighted,
         eui_mean, eui_median, eui_sd,
         heat_mean, heat_median, heat_sd,
         sqft_mean) %>%
  mutate(across(where(is.numeric) & !matches("n_unweighted"),
                ~ round(., 1))) %>%
  print(width = Inf)

cat("\n")

# by ethnicity
cat("--- TABLE 2: By Hispanic/Latino Origin ---\n\n")
table_hispanic <- descriptive_table(recs_mi, "hispanic_cat", "Ethnicity")

table_hispanic %>%
  select(subgroup, n_unweighted,
         eui_mean, eui_median, eui_sd,
         heat_mean, heat_median, heat_sd,
         sqft_mean) %>%
  mutate(across(where(is.numeric) & !matches("n_unweighted"),
                ~ round(., 1))) %>%
  print(width = Inf)

cat("\n")

# by income
cat("--- TABLE 3: By Income Category ---\n\n")
table_income <- descriptive_table(recs_mi, "income_cat", "Income")

table_income %>%
  select(subgroup, n_unweighted,
         eui_mean, eui_median, eui_sd,
         heat_mean, heat_median, heat_sd,
         sqft_mean) %>%
  mutate(across(where(is.numeric) & !matches("n_unweighted"),
                ~ round(., 1))) %>%
  print(width = Inf)

cat("\n")

#race and income cross tabs
cat("--- TABLE 4: Sample Size Cross-Tab (Race x Income) ---\n\n")
cross_tab <- recs_mi %>%
  filter(!is.na(race_cat), !is.na(income_cat)) %>%
  count(race_cat, income_cat) %>%
  pivot_wider(names_from = income_cat, values_from = n, values_fill = 0) %>%
  mutate(Total = rowSums(across(where(is.numeric))))

print(cross_tab, width = Inf)

cat("\nCells with n < 10 should be interpreted with extreme caution.\n")
cat("Consider collapsing categories with very small counts.\n\n")

#### ACS Model
# Use ACS 5-year estimates 2018-2022
acs_year    <- 2022
state_fips  <- "MI"
county_fips <- "Genesee"


# UNITS IN STRUCTURE -- Table B25024
units_in_structure_vars <- c(
  units_total       = "B25024_001",  # Total housing units
  sfh_detached      = "B25024_002",  # 1 unit, detached -  Reference
  sfh_attached      = "B25024_003",  # 1 unit, attached
  units_2           = "B25024_004",  # 2 units                 |
  units_3_4         = "B25024_005",  # 3 or 4 units            |-> Apt 2-4
  units_5_9         = "B25024_006",  # 5 to 9 units            |
  units_10_19       = "B25024_007",  # 10 to 19 units          |-> Apt 5+
  units_20_49       = "B25024_008",  # 20 to 49 units          |
  units_50_plus     = "B25024_009",  # 50 or more units        |
  mobile_home       = "B25024_010",  # Mobile home
  boat_rv_van       = "B25024_011"   # Boat, RV, van 
)

# YEAR STRUCTURE BUILT -- Table B25034
year_built_vars <- c(
  yr_built_total    = "B25034_001",  # Total
  yr_built_2020on   = "B25034_002",  # Built 2020 or later      |-> Combine as
  yr_built_2010_19  = "B25034_003",  # Built 2010 to 2019       |   "2010+"
  yr_built_2000_09  = "B25034_004",  # Built 2000 to 2009       -> Reference ("2000s")
  yr_built_1990_99  = "B25034_005",  # Built 1990 to 1999
  yr_built_1980_89  = "B25034_006",  # Built 1980 to 1989
  yr_built_1970_79  = "B25034_007",  # Built 1970 to 1979
  yr_built_1960_69  = "B25034_008",  # Built 1960 to 1969
  yr_built_1950_59  = "B25034_009",  # Built 1950 to 1959
  yr_built_1940_49  = "B25034_010",  # Built 1940 to 1949       |-> Combine as
  yr_built_pre1940  = "B25034_011"   # Built 1939 or earlier    |   "Before 1950"
)

# HOUSE HEATING FUEL -- Table B25040
heating_fuel_acs_vars <- c(
  fuel_total        = "B25040_001",  # Total occupied housing units
  fuel_gas          = "B25040_002",  # Utility gas (natural gas) -> Reference
  fuel_propane_acs  = "B25040_003",  # Bottled, tank, or LP gas
  fuel_elec_acs     = "B25040_004",  # Electricity
  fuel_oil_acs      = "B25040_005",  # Fuel oil, kerosene, etc.
  fuel_coal         = "B25040_006",  # Coal or coke
  fuel_wood_acs     = "B25040_007",  # Wood
  fuel_solar        = "B25040_008",  # Solar energy
  fuel_other_acs    = "B25040_009",  # Other fuel
  fuel_none         = "B25040_010"   # No fuel used
)

# CONTROL VARIABLES
income_vars <- c(
  median_hh_income  = "B19013_001"   # Median household income
)
household_size_vars <- c(
  avg_hh_size       = "B25010_001"   # Average household size (occupied units)
)
tenure_vars <- c(
  tenure_total      = "B25003_001",  # Total occupied housing units
  tenure_owner      = "B25003_002",  # Owner-occupied
  tenure_renter     = "B25003_003"   # Renter-occupied
)
rooms_vars <- c(
  median_rooms      = "B25018_001"   # Median number of rooms
)

# Poverty -- Table B17017
poverty_vars <- c(
  pov_total         = "B17017_001",
  pov_below         = "B17017_002"
)

# 2B. Educational attainment
education_vars <- c(
  edu_total         = "B15003_001",
  edu_none          = "B15003_002",
  edu_nursery       = "B15003_003",
  edu_kindergarten  = "B15003_004",
  edu_1st           = "B15003_005",
  edu_2nd           = "B15003_006",
  edu_3rd           = "B15003_007",
  edu_4th           = "B15003_008",
  edu_5th           = "B15003_009",
  edu_6th           = "B15003_010",
  edu_7th           = "B15003_011",
  edu_8th           = "B15003_012",
  edu_9th           = "B15003_013",
  edu_10th          = "B15003_014",
  edu_11th          = "B15003_015",
  edu_12th_nodip    = "B15003_016",
  edu_hs_diploma    = "B15003_017",
  edu_associate = "B15003_021",
  edu_bachelor = "B15003_022",
  edu_graduate_1 = "B15003_023",
  edu_graduate_2 =  "B15003_024",
  edu_graduate_3 ="B15003_025"
)

# 2C. Race of Householder 
race_householder_vars <- c(
  race_hh_total     = "B25006_001",
  race_hh_white     = "B25006_002",
  race_hh_black     = "B25006_003",
  race_hh_aian      = "B25006_004",
  race_hh_asian     = "B25006_005",
  race_hh_nhpi      = "B25006_006",
  race_hh_other     = "B25006_007",
  race_hh_two_more  = "B25006_008"
)

# 2D. Hispanic Householder -- Table B25003I
hispanic_householder_vars <- c(
  hisp_hh_total     = "B25003I_001"
)

# 2E. Age of Householder -- Table B25007 (to get % age 65+)
age_householder_vars <- c(
  age_hh_total      = "B25007_001",
  age_own_65_74     = "B25007_009",
  age_own_75_84     = "B25007_010",
  age_own_85plus    = "B25007_011",
  age_rent_65_74    = "B25007_019",
  age_rent_75_84    = "B25007_020",
  age_rent_85plus   = "B25007_021"
)

# pull all acs data

all_vars <- c(
  units_in_structure_vars, year_built_vars, heating_fuel_acs_vars,
  income_vars, household_size_vars, tenure_vars, rooms_vars,
  poverty_vars, education_vars, race_householder_vars,
  hispanic_householder_vars, age_householder_vars
)

genesee_bg <- get_acs(
  geography = "block group",
  variables = all_vars,
  state     = state_fips,
  county    = county_fips,
  year      = acs_year,
  survey    = "acs5",
  geometry  = TRUE,
  output    = "wide"
)


#####
# Block Group Proportions
# Match ACS Variables to RECS Variables
# its corresponding ACS proportion: (count in category) / (total in table).
# proportions are then multiplied by the regression betas.

genesee_est <- genesee_bg %>%
  mutate(
    # --- Housing type proportions (denominator: B25024_001) ---
    pct_sfh_att    = sfh_attachedE      / units_totalE,
    pct_apt_2_4    = (units_2E + units_3_4E) / units_totalE,
    pct_apt_5plus  = (units_5_9E + units_10_19E + units_20_49E + units_50_plusE) / units_totalE,
    pct_mobile     = mobile_homeE       / units_totalE,
    
    # --- Decade built proportions (denominator: B25034_001) ---
    pct_pre1950    = (yr_built_1940_49E + yr_built_pre1940E) / yr_built_totalE,
    pct_1950s      = yr_built_1950_59E  / yr_built_totalE,
    pct_1960s      = yr_built_1960_69E  / yr_built_totalE,
    pct_1970s      = yr_built_1970_79E  / yr_built_totalE,
    pct_1980s      = yr_built_1980_89E  / yr_built_totalE,
    pct_1990s      = yr_built_1990_99E  / yr_built_totalE,
    pct_2000s      = yr_built_2000_09E / yr_built_totalE, #reference
    pct_2010plus   = (yr_built_2020onE + yr_built_2010_19E) / yr_built_totalE,
    
    # --- Heating fuel proportions (denominator: B25040_001) ---
    pct_propane    = fuel_propane_acsE   / fuel_totalE,
    pct_electric   = fuel_elec_acsE      / fuel_totalE,
    pct_fueloil    = fuel_oil_acsE       / fuel_totalE,
    pct_wood       = fuel_wood_acsE      / fuel_totalE,
    
  
    # owner_occupied is a proportion
    pct_owner = tenure_ownerE / tenure_totalE,
    

    pct_poverty    = pov_belowE          / pov_totalE,
    pct_no_diploma = (edu_noneE + edu_nurseryE + edu_kindergartenE +
                        edu_1stE + edu_2ndE + edu_3rdE + edu_4thE + edu_5thE +
                        edu_6thE + edu_7thE + edu_8thE + edu_9thE + edu_10thE +
                        edu_11thE + edu_12th_nodipE) / edu_totalE,
    pct_hs_diploma = edu_hs_diplomaE / edu_totalE,
    pct_associate = edu_associateE / edu_totalE,
    pct_bachelor = edu_bachelorE / edu_totalE,
    pct_graduate = (edu_graduate_1E + edu_graduate_2E + edu_graduate_3E) / edu_totalE,
    pct_white_hh   = race_hh_whiteE      / race_hh_totalE,
    pct_black_hh   = race_hh_blackE      / race_hh_totalE,
    pct_hispanic_hh = hisp_hh_totalE     / tenure_totalE,
    pct_65plus     = (age_own_65_74E + age_own_75_84E + age_own_85plusE +
                        age_rent_65_74E + age_rent_75_84E + age_rent_85plusE) /
      age_hh_totalE
  )



# apply regression betas to estimate block group heating EUI

genesee_est <- genesee_est %>%
  mutate(
    # --- Predicted ln(EUI) ---
    ln_eui_hat =
      betas_eui["(Intercept)"] +
      betas_eui["type_sfh_att"]    * pct_sfh_att +
      betas_eui["type_apt_2_4"]    * pct_apt_2_4 +
      betas_eui["type_apt_5plus"]  * pct_apt_5plus +
      betas_eui["type_mobile"]     * pct_mobile +
      betas_eui["decade_pre1950"]  * pct_pre1950 +
      betas_eui["decade_1950s"]    * pct_1950s +
      betas_eui["decade_1960s"]    * pct_1960s +
      betas_eui["decade_1970s"]    * pct_1970s +
      betas_eui["decade_1980s"]    * pct_1980s +
      betas_eui["decade_1990s"]    * pct_1990s +
      betas_eui["decade_2010plus"] * pct_2010plus +
      betas_eui["fuel_propane"]    * pct_propane +
      betas_eui["fuel_electric"]   * pct_electric +
      betas_eui["fuel_fueloil"]    * pct_fueloil +
      betas_eui["fuel_wood"]       * pct_wood +
      betas_eui["nhsldmem"]        * avg_hh_sizeE +
      betas_eui["owner_occupied"]  * pct_owner +
      betas_eui["totrooms"]        * median_roomsE,
    
    # back transform with smearing correction
    eui_hat = exp(rmse_eui^2 / 2) * exp(ln_eui_hat),
    
    # predicted EUI 
    ln_heat_hat =
      betas_heat["(Intercept)"] +
      betas_heat["type_sfh_att"]    * pct_sfh_att +
      betas_heat["type_apt_2_4"]    * pct_apt_2_4 +
      betas_heat["type_apt_5plus"]  * pct_apt_5plus +
      betas_heat["type_mobile"]     * pct_mobile +
      betas_heat["decade_pre1950"]  * pct_pre1950 +
      betas_heat["decade_1950s"]    * pct_1950s +
      betas_heat["decade_1960s"]    * pct_1960s +
      betas_heat["decade_1970s"]    * pct_1970s +
      betas_heat["decade_1980s"]    * pct_1980s +
      betas_heat["decade_1990s"]    * pct_1990s +
      betas_heat["decade_2010plus"] * pct_2010plus +
      betas_heat["fuel_propane"]    * pct_propane +
      betas_heat["fuel_electric"]   * pct_electric +
      betas_heat["fuel_fueloil"]    * pct_fueloil +
      betas_heat["fuel_wood"]       * pct_wood +
      betas_heat["nhsldmem"]        * avg_hh_sizeE +
      betas_heat["owner_occupied"]  * pct_owner +
      betas_heat["totrooms"]        * median_roomsE,
    
    heat_hat = exp(rmse_heat^2 / 2) * exp(ln_heat_hat)
  )

# RECS Prediction Table
# Extract coefficients with SEs, t-stats, and p-values
eui_coef_table <- broom::tidy(model_eui, conf.int = TRUE) %>%
  mutate(
    # Map dummy variable names to readable labels
    label = dplyr::recode(term,
                   "(Intercept)"    = "Intercept",
                   # Housing type (ref: Single-family detached)
                   "type_sfh_att"   = "Single-family attached",
                   "type_apt_2_4"   = "Apartment, 2-4 units",
                   "type_apt_5plus" = "Apartment, 5+ units",
                   "type_mobile"    = "Mobile home",
                   # Decade built (ref: 2000s)
                   "decade_pre1950"  = "Built before 1950",
                   "decade_1950s"    = "Built 1950s",
                   "decade_1960s"    = "Built 1960s",
                   "decade_1970s"    = "Built 1970s",
                   "decade_1980s"    = "Built 1980s",
                   "decade_1990s"    = "Built 1990s",
                   "decade_2010plus" = "Built 2010+",
                   # Heating fuel (ref: Natural gas)
                   "fuel_propane"  = "Propane",
                   "fuel_electric" = "Electricity",
                   "fuel_fueloil"  = "Fuel oil",
                   "fuel_wood"     = "Wood",
                   # Household / structure
                   "nhsldmem"       = "Household members (count)",
                   "owner_occupied" = "Owner-occupied",
                   "other_occupied" = "Occupied without payment",
                   "totrooms"       = "Total rooms"
    ),
    # Group labels for organizing the table
    group = case_when(
      term == "(Intercept)"                       ~ "Intercept",
      str_starts(term, "type_")                   ~ "Housing type (ref: SF detached)",
      str_starts(term, "decade_")                 ~ "Decade built (ref: 2000s)",
      str_starts(term, "fuel_")                   ~ "Heating fuel (ref: Natural gas)",
      term %in% c("nhsldmem", "owner_occupied",
                  "other_occupied", "totrooms")   ~ "Household & structure",
      TRUE                                        ~ "Other"
    ),
    # Significance stars
    sig = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.10  ~ ".",
      TRUE            ~ ""
    )
  ) %>%
  select(group, label, estimate, std.error, statistic, p.value, sig)


# Build gt table
eui_betas_gt <- eui_coef_table %>%
  gt(groupname_col = "group", rowname_col = "label") %>%
  tab_header(
    title    = "RECS Regression Betas: Heating EUI Model",
    subtitle = "Dependent variable: ln(heating kBTU / sq ft), 2020 RECS Michigan subsample"
  ) %>%
  cols_label(
    estimate  = "β",
    std.error = "SE",
    statistic = "t",
    p.value   = "p-value",
    sig       = ""
  ) %>%
  fmt_number(columns = c(estimate, std.error, statistic), decimals = 3) %>%
  fmt_number(columns = p.value, decimals = 3) %>%
  tab_source_note(
    source_note = "Significance: *** p<0.001, ** p<0.01, * p<0.05, . p<0.10. Survey-weighted (JK1 replicate weights)."
  ) %>%
  tab_options(
    row_group.font.weight = "bold",
    table.font.size = 12
  )

eui_betas_gt
gtsave(eui_betas_gt, here("Project", "Output", "eui_betas_table.docx"))



# Model Step 2. Regression models from RECS Predictions

ols_df <- genesee_est %>%
  st_drop_geometry() %>%
  filter(!is.na(eui_hat)) %>%
  mutate(
    median_income_k = median_hh_incomeE / 1000,
    pct_nonwhite_hh = 1 - pct_white_hh,
    log_median_hh_income = log(median_hh_incomeE)
  ) %>%
  # Drop rows with missing values in any model variable
  drop_na(
    eui_hat, pct_black_hh, pct_hispanic_hh, pct_nonwhite_hh,
    pct_poverty, pct_no_diploma, pct_owner, pct_pre1950,
    median_income_k, pct_65plus, avg_hh_sizeE, median_roomsE
  )


# simple bivariate model
ols_m1 <- lm(eui_hat ~ pct_black_hh, data = ols_df)

summary(ols_m1)

# model with percent Black and Hispanic
ols_m2 <-lm(eui_hat ~ pct_black_hh + pct_hispanic_hh, data = ols_df)

# add SES controls to the model
ols_m3 <- lm(
  eui_hat ~ pct_black_hh + pct_hispanic_hh +
    median_income_k + pct_poverty + pct_no_diploma + pct_65plus,
  data = ols_df
)

summary(ols_m3)

# full model with all controls
ols_df <- ols_df |>
  mutate(
    log_eui = log(eui_hat)
  )




ols_m4 <- lm(
  eui_hat ~ pct_black_hh + pct_hispanic_hh + pct_sfh_att + pct_apt_2_4 +
    pct_apt_5plus + pct_mobile + pct_1950s + pct_1960s + pct_1970s + pct_1980s +
    pct_1990s + pct_2010plus + pct_propane + pct_electric + pct_wood + 
    log_median_hh_income + pct_no_diploma + pct_65plus +
    pct_owner+  + pct_pre1950 + avg_hh_sizeE + median_roomsE,
  data = ols_df
)

summary(ols_m4)


# regression table for model #4
# define labels for groupings
var_lookup <- tibble::tribble(
  ~term,                  ~label,                      ~group,
  "pct_black_hh",          "% Black householders",      "Demographics",
  "pct_hispanic_hh",       "% Hispanic householders",   "Demographics",
  "pct_sfh_att",           "% Single-family attached",  "Housing type (ref: SF detached)",
  "pct_apt_2_4",           "% Apartments, 2–4 units",   "Housing type (ref: SF detached)",
  "pct_apt_5plus",         "% Apartments, 5+ units",    "Housing type (ref: SF detached)",
  "pct_mobile",            "% Mobile homes",            "Housing type (ref: SF detached)",
  "pct_pre1950",           "% Built before 1950",       "Decade built (ref: 2000s)",
  "pct_1950s",             "% Built 1950s",             "Decade built (ref: 2000s)",
  "pct_1960s",             "% Built 1960s",             "Decade built (ref: 2000s)",
  "pct_1970s",             "% Built 1970s",             "Decade built (ref: 2000s)",
  "pct_1980s",             "% Built 1980s",             "Decade built (ref: 2000s)",
  "pct_1990s",             "% Built 1990s",             "Decade built (ref: 2000s)",
  "pct_2010plus",          "% Built 2010 or later",     "Decade built (ref: 2000s)",
  "pct_propane",           "% Propane heating",         "Heating fuel (ref: natural gas)",
  "pct_electric",          "% Electric heating",        "Heating fuel (ref: natural gas)",
  "pct_wood",              "% Wood heating",            "Heating fuel (ref: natural gas)",
  "log_median_hh_income",  "Log median HH income",      "Socioeconomic controls",
  "pct_no_diploma",        "% No HS diploma",           "Socioeconomic controls",
  "pct_65plus",            "% Age 65+",                 "Socioeconomic controls",
  "pct_owner",             "% Owner-occupied",          "Socioeconomic controls",
  "avg_hh_sizeE",          "Average household size",    "Structural controls",
  "median_roomsE",         "Median rooms",              "Structural controls",
  "(Intercept)",           "Constant",                  "Intercept"
)

# tidy model and join labels
m4_tidy <- broom::tidy(ols_m4, conf.int = TRUE, conf.level = 0.95) %>%
  left_join(var_lookup, by = "term") %>%
  mutate(
    stars = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.10  ~ "\u2020",   
      TRUE            ~ ""
    ),
    est_fmt = sprintf("%.3f%s", estimate, stars),
    se_fmt  = sprintf("(%.3f)", std.error),
    ci_fmt  = sprintf("[%.3f, %.3f]", conf.low, conf.high)
  ) %>%
  arrange(factor(group, levels = c(
    "Demographics",
    "Housing type (ref: SF detached)",
    "Decade built (ref: 2000s)",
    "Heating fuel (ref: natural gas)",
    "Socioeconomic controls",
    "Structural controls",
    "zzz_Intercept"
  ))) %>%
  mutate(group = if_else(group == "zzz_Intercept", "", group)) %>%
  select(group, label, est_fmt, se_fmt, ci_fmt, p.value)

# model fit statistics
m4_glance <- broom::glance(ols_m4)
n_obs       <- nobs(ols_m4)
r2          <- m4_glance$r.squared
adj_r2      <- m4_glance$adj.r.squared
f_stat      <- m4_glance$statistic
f_pval      <- m4_glance$p.value
rmse_m4     <- sqrt(mean(residuals(ols_m4)^2))
df_resid    <- m4_glance$df.residual

# build table
m4_gt <- m4_tidy %>%
  gt(groupname_col = "group", rowname_col = "label") %>%
  tab_header(
    title    = md("**Table X.** OLS regression: Block-group predicted heating EUI"),
    subtitle = md("*Genesee County, Michigan — ACS 2018–2022 block groups*")
  ) %>%
  cols_label(
    est_fmt = md("**Estimate**"),
    se_fmt  = md("**SE**"),
    ci_fmt  = md("**95% CI**"),
    p.value = md("**p**")
  ) %>%
  fmt_number(columns = p.value, decimals = 3) %>%
  cols_align(align = "center", columns = c(est_fmt, se_fmt, ci_fmt, p.value)) %>%
  cols_align(align = "left",   columns = label) %>%
  # Fit statistics footer
  tab_source_note(source_note = md(sprintf(
    "Observations: %s &nbsp;&nbsp;|&nbsp;&nbsp; R² = %.3f &nbsp;&nbsp;|&nbsp;&nbsp; Adj. R² = %.3f &nbsp;&nbsp;|&nbsp;&nbsp; RMSE = %.3f &nbsp;&nbsp;|&nbsp;&nbsp; F(%d, %d) = %.2f, p %s",
    format(n_obs, big.mark = ","),
    r2, adj_r2, rmse_m4,
    ols_m4$rank - 1, df_resid, f_stat,
    if (f_pval < 0.001) "< 0.001" else sprintf("= %.3f", f_pval)
  ))) %>%
  tab_source_note(source_note = md(
    "*Significance: \\*\\*\\* p < 0.001, \\*\\* p < 0.01, \\* p < 0.05, † p < 0.10. Standard errors in parentheses. Dependent variable is predicted heating EUI (kBTU/sq ft) from the small-area estimation procedure described in Section X.*"
  )) %>%
  tab_options(
    table.font.size           = 11,
    heading.title.font.size   = 14,
    heading.subtitle.font.size = 11,
    row_group.font.weight     = "bold",
    row_group.background.color = "#f5f5f5",
    column_labels.font.weight  = "bold",
    table.border.top.style    = "solid",
    table.border.bottom.style = "solid",
    data_row.padding          = px(4)
  )

# Preview in Viewer
m4_gt

# save 
gtsave(m4_gt, here::here("Project", "Output", "ols_m4_regression_table.docx"))

# coefficient plot
# Extract tidy coefficients with 95% CIs from Model 4
coef_df <- tidy(ols_m4, conf.int = TRUE, conf.level = 0.95) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    # Clean variable labels
    label = case_match(
      term,
      "pct_black_hh"    ~ "% Black Householders",
      "pct_hispanic_hh" ~ "% Hispanic Householders",
      "log_median_hh_income" ~ "Log Median HH Income",
      "pct_poverty"     ~ "% Below Poverty",
      "pct_no_diploma"  ~ "% No HS Diploma",
      "pct_65plus"      ~ "% Age 65+",
      "pct_owner"       ~ "% Owner-Occupied",
      "pct_pre1950"     ~ "% Pre-1950 Housing",
      "avg_hh_sizeE"    ~ "Avg. Household Size",
      "median_roomsE"   ~ "Median Rooms",
      "pct_sfh_att" ~ "% Single Family Attached",
      "pct_apt_2_4" ~ "% Apartments 2-4 Units",
      "pct_apt_5plus" ~ "% Apartments 5+ Units",
      "pct_mobile" ~ "% Mobile Homes",
      "pct_1950s" ~ "% 1950s Housing",
      "pct_1960s" ~ "% 1960s Housing",
      "pct_1970s" ~ "%1970s Housing",
      "pct_1980s" ~ "%1980s Housing",
      "pct_1990s" ~ "%1990s Housing",
      "pct_wood" ~ "% Wood Heating",
      "pct_2010plus" ~ "%2010+ Housing",
      "pct_propane" ~ "% Propane Heating",
      "pct_electric" ~ "% Electric Heating",
      .default = term
    ),
    # Flag significance for coloring
    significance = case_when(
      p.value < 0.01 ~ "p < 0.01",
      p.value < 0.05 ~ "p < 0.05",
      p.value < 0.10 ~ "p < 0.10",
      TRUE           ~ "Not Significant"
    ),
    significance = factor(significance,
                          levels = c("p < 0.01", "p < 0.05",
                                     "p < 0.10", "Not Significant")),
    # Order variables by estimate magnitude for readability
    label = reorder(label, estimate)
  )

# Build coefficient plot
coef_plot <- ggplot(coef_df, aes(x = estimate, y = label, color = significance)) +
  # Vertical reference line at zero
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40", linewidth = 0.5) +
  # Confidence interval segments
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                width = 0.2, linewidth = 0.7, orientation = "y") +
  # Point estimates
  geom_point(size = 3) +
  # Color scale
  scale_color_manual(
    name = "Significance",
    values = c(
      "p < 0.01"         = "#d62728",
      "p < 0.05"         = "#ff7f0e",
      "p < 0.10"         = "#bcbd22",
      "Not Significant"  = "gray60"
    )
  ) +
  labs(
    title    = "OLS Coefficient Estimates: Predictors of Heating EUI",
    subtitle = paste0("Genesee County Block Groups (N = ",
                      nobs(ols_m4), ")\n",
                      "Dependent Variable: Heating EUI"),
    x        = "Coefficient Estimate with 95% Confidence Interval",
    y        = NULL,
    caption  = paste0(
      "Source: 2020 RECS model predictions applied to 2018–2022 ACS block group data.\n",
      "Dashed line at zero indicates no association. ",
      "R² = ", round(summary(ols_m4)$r.squared, 3),
      ", Adj. R² = ", round(summary(ols_m4)$adj.r.squared, 3))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14),
    plot.subtitle    = element_text(size = 10, color = "gray30"),
    plot.caption     = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y      = element_text(size = 11),
    legend.position  = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(linetype = "dotted", color = "gray85")
  )

coef_plot

ggsave(
  plot     = coef_plot,
  filename = "Project/Output/coef_plot_model4.png",
  width    = 9,
  height   = 6,
  dpi      = 300,
  device   = png
)


# model 5 robustness check without housing age variables
ols_m5 <- lm(
  eui_hat ~ pct_black_hh + pct_hispanic_hh + pct_sfh_att + pct_apt_2_4 +
    pct_apt_5plus + pct_mobile + pct_propane + pct_electric + pct_wood + 
    log_median_hh_income + pct_no_diploma + pct_65plus +
    pct_owner+  +  avg_hh_sizeE + median_roomsE,
  data = ols_df
)

summary(ols_m5)

# cross validation of out of sample error
set.seed(1234)

# new model frame
model_rhs_vars <- c(
  "type_sfh_att","type_apt_2_4","type_apt_5plus","type_mobile",
  "decade_pre1950","decade_1950s","decade_1960s","decade_1970s",
  "decade_1980s","decade_1990s","decade_2010plus",
  "fuel_propane","fuel_electric","fuel_fueloil","fuel_wood",
  "nhsldmem","owner_occupied","other_occupied","totrooms"
)

cv_data <- recs_mi %>%
  select(ln_eui, ln_heat, heat_eui, total_heat_kbtu, nweight,
         all_of(model_rhs_vars)) %>%
  drop_na()

n_obs <- nrow(cv_data)

rhs_formula <- paste(model_rhs_vars, collapse = " + ")
form_eui  <- as.formula(paste("ln_eui  ~", rhs_formula))
form_heat <- as.formula(paste("ln_heat ~", rhs_formula))

# Survey Weight R2 and RMSE
w_r2   <- function(y, yhat, w) {
  1 - sum(w * (y - yhat)^2) / sum(w * (y - weighted.mean(y, w))^2)
}
w_rmse <- function(y, yhat, w) sqrt(weighted.mean((y - yhat)^2, w))


#K-Fold Cross Validation of RECS

# 10-fold CV. Weighted lm() inside the loop
K <- 10
folds <- sample(rep(1:K, length.out = n_obs))

cv_pred_ln_eui  <- numeric(n_obs)
cv_pred_ln_heat <- numeric(n_obs)

for (k in 1:K) {
  train <- cv_data[folds != k, ]
  test  <- cv_data[folds == k, ]
  fit_e <- lm(form_eui,  data = train, weights = nweight)
  fit_h <- lm(form_heat, data = train, weights = nweight)
  cv_pred_ln_eui [folds == k] <- predict(fit_e, newdata = test)
  cv_pred_ln_heat[folds == k] <- predict(fit_h, newdata = test)
}

# Log-scale CV diagnostics 
cv_r2_eui_log    <- w_r2  (cv_data$ln_eui,  cv_pred_ln_eui,  cv_data$nweight)
cv_rmse_eui_log  <- w_rmse(cv_data$ln_eui,  cv_pred_ln_eui,  cv_data$nweight)
cv_r2_heat_log   <- w_r2  (cv_data$ln_heat, cv_pred_ln_heat, cv_data$nweight)
cv_rmse_heat_log <- w_rmse(cv_data$ln_heat, cv_pred_ln_heat, cv_data$nweight)

# Original-scale CV with Duan smearing computed from CV residuals
smear_eui_cv  <- weighted.mean(exp(cv_data$ln_eui  - cv_pred_ln_eui),
                               cv_data$nweight)
smear_heat_cv <- weighted.mean(exp(cv_data$ln_heat - cv_pred_ln_heat),
                               cv_data$nweight)

cv_pred_eui_orig  <- smear_eui_cv  * exp(cv_pred_ln_eui)
cv_pred_heat_orig <- smear_heat_cv * exp(cv_pred_ln_heat)

cv_r2_eui_orig    <- w_r2  (cv_data$heat_eui,        cv_pred_eui_orig,
                            cv_data$nweight)
cv_rmse_eui_orig  <- w_rmse(cv_data$heat_eui,        cv_pred_eui_orig,
                            cv_data$nweight)
cv_r2_heat_orig   <- w_r2  (cv_data$total_heat_kbtu, cv_pred_heat_orig,
                            cv_data$nweight)
cv_rmse_heat_orig <- w_rmse(cv_data$total_heat_kbtu, cv_pred_heat_orig,
                            cv_data$nweight)

# In-sample comparison from the original svyglm fits 
in_r2_eui_log  <- w_r2(cv_data$ln_eui,  fitted(model_eui),  cv_data$nweight)
in_r2_heat_log <- w_r2(cv_data$ln_heat, fitted(model_heat), cv_data$nweight)

# 10-FOLD CV: Heating EUI Model
cat(sprintf("  In-sample R^2  (log scale):                 %.4f\n",
            in_r2_eui_log))
cat(sprintf("  CV R^2         (log scale):                 %.4f\n",
            cv_r2_eui_log))
cat(sprintf("  CV R^2         (kBTU/sqft, smear-corrected):%.4f\n",
            cv_r2_eui_orig))
cat(sprintf("  In-sample RMSE (log):                       %.4f\n", rmse_eui))
cat(sprintf("  CV RMSE        (log):                       %.4f\n",
            cv_rmse_eui_log))
cat(sprintf("  CV RMSE        (kBTU/sqft):                 %.2f\n",
            cv_rmse_eui_orig))
cat(sprintf("  Optimism (in-sample - CV, log scale):       %.4f\n\n",
            in_r2_eui_log - cv_r2_eui_log))

# 10-FOLD CV: Total Heating Consumption Model
cat(sprintf("  In-sample R^2  (log scale):                 %.4f\n",
            in_r2_heat_log))
cat(sprintf("  CV R^2         (log scale):                 %.4f\n",
            cv_r2_heat_log))
cat(sprintf("  CV R^2         (kBTU, smear-corrected):     %.4f\n",
            cv_r2_heat_orig))
cat(sprintf("  CV RMSE        (log):                       %.4f\n",
            cv_rmse_heat_log))
cat(sprintf("  CV RMSE        (kBTU):                      %.0f\n\n",
            cv_rmse_heat_orig))



# spatial regression models
# Build on Model 4 with spatial structure
# Use the sf version of the data with the same variables as ols_m4
spatial_df <- genesee_est %>%
  filter(!is.na(eui_hat)) %>%
  mutate(
    median_income_k = median_hh_incomeE / 1000,
    pct_nonwhite_hh = 1 - pct_white_hh,
    log_median_hh_income = log(median_hh_incomeE)
  ) %>%
  drop_na(
    eui_hat, pct_black_hh, pct_hispanic_hh,
    pct_poverty, pct_no_diploma, pct_65plus,
    pct_owner, pct_pre1950, avg_hh_sizeE, median_roomsE,
    median_income_k
  )

# Ensure valid geometries
spatial_df <- st_make_valid(spatial_df)

# Build spatial weights
nb_sp <- poly2nb(spatial_df, queen = TRUE)

# Remove isolated block groups with no neighbors
has_nb <- card(nb_sp) > 0
if (sum(!has_nb) > 0) {
  spatial_df <- spatial_df[has_nb, ]
  nb_sp <- poly2nb(spatial_df, queen = TRUE)
}

# Row-standardized weights
lw_sp <- nb2listw(nb_sp, style = "W", zero.policy = TRUE)

# Define the model formula (same as ols_m4)
spatial_formula <- eui_hat ~ pct_black_hh + pct_hispanic_hh + pct_sfh_att + pct_apt_2_4 +
  pct_apt_5plus + pct_mobile + pct_1950s + pct_1960s + pct_1970s + pct_1980s +
  pct_1990s + pct_2010plus + pct_propane + pct_electric + pct_wood + 
  log_median_hh_income + pct_no_diploma + pct_65plus +
  pct_owner+  + pct_pre1950 + avg_hh_sizeE + median_roomsE

#baseline ols

ols_spatial <- lm(spatial_formula, data = spatial_df)

summary(ols_spatial)

# Confirm spatial autocorrelation in OLS residuals
moran_ols <- moran.test(residuals(ols_spatial), lw_sp, zero.policy = TRUE)

print(moran_ols)
cat("Moran's I on OLS residuals:", round(moran_ols$estimate[1], 4),
    " p =", formatC(moran_ols$p.value, format = "e", digits = 3), "\n\n")


# lagrange multiplier test

lm_tests <- lm.RStests(ols_spatial, lw_sp,
                       test = c("LMerr", "LMlag", "RLMerr", "RLMlag"))

print(summary(lm_tests))


# Extract p-values for automated selection
p_LMerr  <- lm_tests$LMerr$p.value
p_LMlag  <- lm_tests$LMlag$p.value
p_RLMerr <- lm_tests$RLMerr$p.value
p_RLMlag <- lm_tests$RLMlag$p.value


# spatial error model

sem_model <- errorsarlm(spatial_formula, data = spatial_df,
                        listw = lw_sp, zero.policy = TRUE)

summary(sem_model)



# Check if residual autocorrelation is resolved
moran_sem <- moran.test(residuals(sem_model), lw_sp, zero.policy = TRUE)
cat("Moran's I on SEM residuals:", round(moran_sem$estimate[1], 4),
    " p =", formatC(moran_sem$p.value, format = "e", digits = 3), "\n")

if (moran_sem$p.value > 0.05) {
  cat("  Spatial autocorrelation resolved in SEM residuals.\n\n")
} else {
  cat("  WARNING: Residual spatial autocorrelation persists.\n")
  cat("  Consider a higher-order or SARAR specification.\n\n")
}


# spatial lag model

slm_model <- lagsarlm(spatial_formula, data = spatial_df,
                      listw = lw_sp, zero.policy = TRUE)

summary(slm_model)

# Check residuals
moran_slm <- moran.test(residuals(slm_model), lw_sp, zero.policy = TRUE)
cat("Moran's I on SLM residuals:", round(moran_slm$estimate[1], 4),
    " p =", formatC(moran_slm$p.value, format = "e", digits = 3), "\n\n")


# coefficient comparison table
# Extract coefficients and SEs from each model
extract_coefs <- function(model, model_name, is_spatial = FALSE) {
  if (is_spatial) {
    s <- summary(model)
    coef_table <- s$Coef
    tibble(
      term      = rownames(coef_table),
      estimate  = coef_table[, "Estimate"],
      std.error = coef_table[, "Std. Error"],
      p.value   = coef_table[, "Pr(>|z|)"],
      model     = model_name
    )
  } else {
    tidy(model) %>%
      select(term, estimate, std.error, p.value) %>%
      mutate(model = model_name)
  }
}

comp_table <- bind_rows(
  extract_coefs(ols_spatial, "OLS", is_spatial = FALSE),
  extract_coefs(sem_model, "SEM", is_spatial = TRUE),
  extract_coefs(slm_model, "SLM", is_spatial = TRUE)
)

# Focus on race/ethnicity variables
race_comparison <- comp_table %>%
  filter(term %in% c("pct_black_hh", "pct_hispanic_hh")) %>%
  mutate(
    label = case_match(
      term,
      "pct_black_hh"    ~ "% Black Householders",
      "pct_hispanic_hh" ~ "% Hispanic Householders"
    ),
    estimate  = round(estimate, 4),
    std.error = round(std.error, 4),
    p.value   = formatC(p.value, format = "e", digits = 2),
    sig = case_when(
      as.numeric(p.value) < 0.001 ~ "***",
      as.numeric(p.value) < 0.01  ~ "**",
      as.numeric(p.value) < 0.05  ~ "*",
      as.numeric(p.value) < 0.10  ~ "†",
      TRUE                        ~ ""
    )
  ) %>%
  select(label, model, estimate, std.error, p.value, sig)

print(race_comparison, n = Inf, width = Inf)

# model fit comparison
fit_comparison <- tibble(
  Model = c("OLS", "Spatial Error (SEM)", "Spatial Lag (SLM)"),
  AIC   = c(AIC(ols_spatial), AIC(sem_model), AIC(slm_model)),
  LogLik = c(logLik(ols_spatial), logLik(sem_model), logLik(slm_model)),
  Moran_I_resid = c(
    round(moran_ols$estimate[1], 4),
    round(moran_sem$estimate[1], 4),
    round(moran_slm$estimate[1], 4)
  ),
  Moran_p = c(
    formatC(moran_ols$p.value, format = "e", digits = 2),
    formatC(moran_sem$p.value, format = "e", digits = 2),
    formatC(moran_slm$p.value, format = "e", digits = 2)
  )
) %>%
  mutate(
    AIC    = round(AIC, 1),
    LogLik = round(LogLik, 1)
  )

print(fit_comparison, width = Inf)

cat("\nPreferred model has LOWEST AIC and non-significant Moran's I\n")
cat("on residuals (spatial autocorrelation resolved).\n\n")


# =========================================================================
# STEP 7: COEFFICIENT PLOT COMPARING OLS, SEM, AND SLM
# =========================================================================

# Build data for plotting all three models
plot_data <- comp_table %>%
  filter(term != "(Intercept)") %>%
  mutate(
    label = case_match(
      term,
      "pct_black_hh"    ~ "% Black Householders",
      "pct_hispanic_hh" ~ "% Hispanic Householders",
      "log_median_hh_income" ~ "Log Median HH Income",
      "pct_poverty"     ~ "% Below Poverty",
      "pct_no_diploma"  ~ "% No HS Diploma",
      "pct_65plus"      ~ "% Age 65+",
      "pct_owner"       ~ "% Owner-Occupied",
      "pct_pre1950"     ~ "% Pre-1950 Housing",
      "avg_hh_sizeE"    ~ "Avg. Household Size",
      "median_roomsE"   ~ "Median Rooms",
      "pct_sfh_att" ~ "% Single Family Attached",
      "pct_apt_2_4" ~ "% Apartments 2-4 Units",
      "pct_apt_5plus" ~ "% Apartments 5+ Units",
      "pct_mobile" ~ "% Mobile Homes",
      "pct_1950s" ~ "% 1950s Housing",
      "pct_1960s" ~ "% 1960s Housing",
      "pct_1970s" ~ "%1970s Housing",
      "pct_1980s" ~ "%1980s Housing",
      "pct_1990s" ~ "%1990s Housing",
      "pct_wood" ~ "% Wood Heating",
      "pct_2010plus" ~ "%2010+ Housing",
      "pct_propane" ~ "% Propane Heating",
      "pct_electric" ~ "% Electric Heating",
      .default = term
    ),
    conf.low  = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error,
    model = factor(model, levels = c("OLS", "SEM", "SLM"))
  )

# Order variables by OLS estimate
var_order <- plot_data %>%
  filter(model == "OLS") %>%
  arrange(estimate) %>%
  pull(label)

plot_data <- plot_data %>%
  mutate(label = factor(label, levels = var_order))

spatial_coef_plot <- ggplot(plot_data,
                            aes(x = estimate, y = label,
                                color = model, shape = model)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "gray40", linewidth = 0.5) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                width = 0.2, linewidth = 0.6,
                orientation = "y",
                position = position_dodge(width = 0.5)) +
  geom_point(size = 2.5,
             position = position_dodge(width = 0.5)) +
  scale_color_manual(
    name = "Model",
    values = c("OLS" = "#1f77b4", "SEM" = "#d62728", "SLM" = "#2ca02c")
  ) +
  scale_shape_manual(
    name = "Model",
    values = c("OLS" = 16, "SEM" = 17, "SLM" = 15)
  ) +
  labs(
    title    = "Coefficient Comparison: OLS vs Spatial Models",
    subtitle = paste0("Genesee County Block Groups (N = ", nrow(spatial_df),
                      ")\nDependent Variable: Heating EUI"),
    x        = "Coefficient Estimate (95% CI)",
    y        = NULL,
    caption  = paste0(
      "SEM = Spatial Error Model, SLM = Spatial Lag Model.\n",
      "Queen contiguity weights, row-standardized. ",
      "Dashed line = no effect.")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 13),
    plot.subtitle      = element_text(size = 10, color = "gray30"),
    plot.caption       = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y        = element_text(size = 10),
    legend.position    = "bottom",
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(linetype = "dotted", color = "gray85")
  )

spatial_coef_plot

ggsave(
  plot     = spatial_coef_plot,
  filename = "Project/Output/coef_plot_spatial_comparison.png",
  width    = 10,
  height   = 7,
  dpi      = 300,
  device   = png
)

# OLS, SEM, and SLM Comparison Plot
get_coefs <- function(model, model_name, is_spatial = FALSE) {
  if (is_spatial) {
    ct <- summary(model)$Coef
    tibble(
      term      = rownames(ct),
      estimate  = ct[, "Estimate"],
      std.error = ct[, "Std. Error"],
      p.value   = ct[, "Pr(>|z|)"],
      model     = model_name
    )
  } else {
    broom::tidy(model) |>
      transmute(term, estimate, std.error, p.value, model = model_name)
  }
}

coefs_all <- bind_rows(
  get_coefs(ols_spatial, "OLS"),
  get_coefs(sem_model,   "SEM", is_spatial = TRUE),
  get_coefs(slm_model,   "SLM", is_spatial = TRUE)
)

# variable labels
var_labels <- c(
  "(Intercept)"          = "Intercept",
  "pct_black_hh"         = "% Black Householders",
  "pct_hispanic_hh"      = "% Hispanic Householders",
  "pct_sfh_att"          = "% Single Family Attached",
  "pct_apt_2_4"          = "% Apartments 2\u20134 Units",
  "pct_apt_5plus"        = "% Apartments 5+ Units",
  "pct_mobile"           = "% Mobile Homes",
  "pct_1950s"            = "% 1950s Housing",
  "pct_1960s"            = "% 1960s Housing",
  "pct_1970s"            = "% 1970s Housing",
  "pct_1980s"            = "% 1980s Housing",
  "pct_1990s"            = "% 1990s Housing",
  "pct_2010plus"         = "% 2010+ Housing",
  "pct_propane"          = "% Propane Heating",
  "pct_electric"         = "% Electric Heating",
  "pct_wood"             = "% Wood Heating",
  "log_median_hh_income" = "Log Median HH Income",
  "pct_no_diploma"       = "% No HS Diploma",
  "pct_65plus"           = "% Age 65+",
  "pct_owner"            = "% Owner-Occupied",
  "pct_pre1950"          = "% Pre-1950 Housing",
  "avg_hh_sizeE"         = "Avg. Household Size",
  "median_roomsE"        = "Median Rooms"
)

# table formatting
add_stars <- function(p) {
  case_when(
    is.na(p)  ~ "",
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    p < 0.10  ~ "\u2020",   # dagger
    TRUE      ~ ""
  )
}

fmt_num <- function(x, d = 3) formatC(x, format = "f", digits = d)

fmt_p <- function(p) {
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
}

# build put SE and Coefficients together
coef_long <- coefs_all |>
  mutate(
    est_str = paste0(fmt_num(estimate), add_stars(p.value)),
    se_str  = paste0("(", fmt_num(std.error), ")")
  ) |>
  select(term, model, est_str, se_str)

est_wide <- coef_long |>
  select(term, model, est_str) |>
  pivot_wider(names_from = model, values_from = est_str) |>
  mutate(row_type = "est")

se_wide <- coef_long |>
  select(term, model, se_str) |>
  pivot_wider(names_from = model, values_from = se_str) |>
  mutate(row_type = "se")

coef_block <- bind_rows(est_wide, se_wide) |>
  mutate(
    label = ifelse(term %in% names(var_labels), var_labels[term], term),
    order = match(term, names(var_labels))
  ) |>
  arrange(order, factor(row_type, levels = c("est", "se"))) |>
  mutate(
    label = ifelse(row_type == "se", "", label),
    rowid = paste0(term, "_", row_type)
  ) |>
  select(rowid, label, OLS, SEM, SLM)

# spatial autoregressive coefficients
lambda_est <- sem_model$lambda
lambda_se  <- sem_model$lambda.se
lambda_p   <- 2 * (1 - pnorm(abs(lambda_est / lambda_se)))

rho_est <- slm_model$rho
rho_se  <- slm_model$rho.se
rho_p   <- 2 * (1 - pnorm(abs(rho_est / rho_se)))

spatial_block <- tibble(
  rowid = c("lambda_est", "lambda_se", "rho_est", "rho_se"),
  label = c("\u03BB (Spatial Error)", "", "\u03C1 (Spatial Lag)", ""),
  OLS   = c("\u2014", "", "\u2014", ""),
  SEM   = c(paste0(fmt_num(lambda_est), add_stars(lambda_p)),
            paste0("(", fmt_num(lambda_se), ")"),
            "\u2014", ""),
  SLM   = c("\u2014", "",
            paste0(fmt_num(rho_est), add_stars(rho_p)),
            paste0("(", fmt_num(rho_se), ")"))
)

# goodness of fit stats
gof_block <- tibble(
  rowid = c("nobs", "aic", "loglik", "moran_i", "moran_p"),
  label = c("Observations", "AIC", "Log-Likelihood",
            "Moran's I (residuals)", "Moran's I p-value"),
  OLS = c(
    formatC(nobs(ols_spatial), big.mark = ",", format = "d"),
    fmt_num(AIC(ols_spatial), 1),
    fmt_num(as.numeric(logLik(ols_spatial)), 1),
    fmt_num(moran_ols$estimate[1]),
    fmt_p(moran_ols$p.value)
  ),
  SEM = c(
    formatC(nobs(sem_model), big.mark = ",", format = "d"),
    fmt_num(AIC(sem_model), 1),
    fmt_num(as.numeric(logLik(sem_model)), 1),
    fmt_num(moran_sem$estimate[1]),
    fmt_p(moran_sem$p.value)
  ),
  SLM = c(
    formatC(nobs(slm_model), big.mark = ",", format = "d"),
    fmt_num(AIC(slm_model), 1),
    fmt_num(as.numeric(logLik(slm_model)), 1),
    fmt_num(moran_slm$estimate[1]),
    fmt_p(moran_slm$p.value)
  )
)

# stack blocks for gt
final_tbl <- bind_rows(
  coef_block    |> mutate(group = "Coefficients"),
  spatial_block |> mutate(group = "Spatial Parameters"),
  gof_block     |> mutate(group = "Model Fit")
) |>
  mutate(group = factor(group,
                        levels = c("Coefficients",
                                   "Spatial Parameters",
                                   "Model Fit")))

# create table
reg_gt <- final_tbl |>
  select(group, label, OLS, SEM, SLM) |>
  gt(groupname_col = "group", rowname_col = "label") |>
  tab_header(
    title    = md("**Regression Comparison: OLS, SEM, and SLM**"),
    subtitle = md(paste0(
      "Genesee County Block Groups (N = ", nrow(spatial_df),
      "). Dependent variable: Heating EUI."
    ))
  ) |>
  cols_label(
    OLS = md("**OLS**"),
    SEM = md("**SEM**"),
    SLM = md("**SLM**")
  ) |>
  cols_align(align = "center", columns = c(OLS, SEM, SLM)) |>
  cols_align(align = "left",   columns = "label") |>
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) |>
  tab_style(
    style = cell_text(style = "italic", color = "gray40"),
    locations = cells_body(
      columns = c(OLS, SEM, SLM),
      rows = grepl("^\\(", OLS) | grepl("^\\(", SEM) | grepl("^\\(", SLM)
    )
  ) |>
  tab_source_note(source_note = md(
    "Standard errors in parentheses. Significance: \\*\\*\\* p<0.001, \\*\\* p<0.01, \\* p<0.05, \u2020 p<0.10. \\
    SEM = Spatial Error Model; SLM = Spatial Lag Model. \\
    Queen contiguity weights, row-standardized."
  )) |>
  tab_options(
    table.font.size         = px(12),
    heading.title.font.size = px(15),
    heading.subtitle.font.size = px(11),
    row_group.font.weight   = "bold",
    row_group.background.color = "#f3f3f3",
    data_row.padding        = px(3),
    source_notes.font.size  = px(10),
    column_labels.font.weight = "bold"
  )

reg_gt

 gtsave(reg_gt, filename = "Project/Output/regression_comparison_table.docx")


###############################################################################
# DESCRIPTIVE TABLES: Estimated Heating EUI by Race, Ethnicity, Income
# ACS Block Group Level — Genesee County, MI
#
# Purpose: Examine how the predicted block group EUI varies across
# racial/ethnic composition and income characteristics.
# block-group-level ecological characteristics, NOT household-level
# data. A block group categorized as "Majority Black" means >50% of
# householders in that block group are Black — it does not mean every
# household in it is Black. Interpret patterns as area-level associations,
# not individual-level relationships (ecological fallacy).
#

# =========================================================================
# PREPARE BLOCK GROUP CLASSIFICATION VARIABLES
# =========================================================================

genesee_desc <- genesee_est %>%
  st_drop_geometry() %>%
  filter(!is.na(eui_hat), !is.na(heat_hat)) %>%
  mutate(
    
    # -----------------------------------------------------------------
    # RACIAL COMPOSITION OF BLOCK GROUP
    # Classify by plurality/majority race of householder
    # -----------------------------------------------------------------
    
    # Majority categories (>50% of householders)
    race_majority = case_when(
      pct_white_hh > 0.50 ~ "Majority White",
      pct_black_hh > 0.50 ~ "Majority Black",
      TRUE                ~ "No Majority"
    ),
    race_majority = factor(race_majority,
                           levels = c("Majority White", "Majority Black",
                                      "No Majority")),
    
    # Finer-grained: quartiles of % Black householders
    pct_black_quartile = cut(
      pct_black_hh,
      breaks = c(-Inf, 0.10, 0.25, 0.50, Inf),
      labels = c("< 10% Black", "10-25% Black",
                 "25-50% Black", "> 50% Black"),
      right = TRUE
    ),
    
    # -----------------------------------------------------------------
    # HISPANIC/LATINO COMPOSITION
    # Hispanic populations in Genesee County may be small, so use a
    # binary split rather than quartiles
    # -----------------------------------------------------------------
    
    hispanic_cat = case_when(
      pct_hispanic_hh > 0.10 ~ "> 10% Hispanic",
      TRUE                   ~ "<= 10% Hispanic"
    ),
    hispanic_cat = factor(hispanic_cat,
                          levels = c("<= 10% Hispanic", "> 10% Hispanic")),
    
    # -----------------------------------------------------------------
    # MEDIAN HOUSEHOLD INCOME CATEGORIES
    # Using thresholds relevant to Genesee County / Flint context
    # -----------------------------------------------------------------
    
    income_cat = cut(
      median_hh_incomeE,
      breaks = c(-Inf, 25000, 40000, 60000, 80000, Inf),
      labels = c("< $25,000", "$25,000-$39,999", "$40,000-$59,999",
                 "$60,000-$79,999", "$80,000+"),
      right = FALSE
    ),
    
    # -----------------------------------------------------------------
    # POVERTY RATE CATEGORIES
    # -----------------------------------------------------------------
    
    poverty_cat = cut(
      pct_poverty,
      breaks = c(-Inf, 0.10, 0.20, 0.30, Inf),
      labels = c("< 10%", "10-20%", "20-30%", "> 30%"),
      right = TRUE
    ),
    
    # -----------------------------------------------------------------
    # HOUSING AGE PROFILE (share pre-1950)
    # -----------------------------------------------------------------
    
    old_housing_cat = cut(
      pct_pre1950,
      breaks = c(-Inf, 0.25, 0.50, 0.75, Inf),
      labels = c("< 25% Pre-1950", "25-50% Pre-1950",
                 "50-75% Pre-1950", "> 75% Pre-1950"),
      right = TRUE
    )
  )


# =========================================================================
# HELPER FUNCTION: Block-group-level descriptive table
#
# Since these are already block-group estimates (not survey microdata),
# we use simple unweighted statistics. Each row is one block group.
# =========================================================================

bg_descriptive_table <- function(data, group_var, group_label) {
  
  group_sym <- sym(group_var)
  
  data %>%
    filter(!is.na(!!group_sym)) %>%
    group_by(!!group_sym) %>%
    summarize(
      n_block_groups = n(),
      
      # EUI
      eui_mean   = mean(eui_hat, na.rm = TRUE),
      eui_median = median(eui_hat, na.rm = TRUE),
      eui_sd     = sd(eui_hat, na.rm = TRUE),
      eui_min    = min(eui_hat, na.rm = TRUE),
      eui_max    = max(eui_hat, na.rm = TRUE),
      
      # Heating consumption
      heat_mean   = mean(heat_hat, na.rm = TRUE),
      heat_median = median(heat_hat, na.rm = TRUE),
      heat_sd     = sd(heat_hat, na.rm = TRUE),
      
      # Context variables (means across block groups)
      mean_pct_pre1950  = mean(pct_pre1950, na.rm = TRUE),
      mean_pct_owner    = mean(pct_owner, na.rm = TRUE),
      mean_median_income = mean(median_hh_incomeE, na.rm = TRUE),
      
      .groups = "drop"
    ) %>%
    mutate(grouping = group_label) %>%
    rename(subgroup = !!group_sym)
}


# =========================================================================
# GENERATE TABLES
# =========================================================================

cat("============================================================\n")
cat("  DESCRIPTIVE STATISTICS: Estimated EUI by Block Group\n")
cat("  Characteristics — Genesee County, MI\n")
cat("============================================================\n\n")
cat("  Unit of analysis: Census block group\n")
cat("  Total block groups:", nrow(genesee_desc), "\n\n")


# --- Table 1: By Racial Majority ---
cat("--- TABLE 1: By Racial Majority of Block Group ---\n\n")
table1 <- bg_descriptive_table(genesee_desc, "race_majority", "Race Majority")

table1 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd, eui_min, eui_max,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, eui_min, eui_max, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 2: By % Black Householders (quartiles) ---
cat("--- TABLE 2: By Percent Black Householders ---\n\n")
table2 <- bg_descriptive_table(genesee_desc, "pct_black_quartile",
                               "% Black Householders")

table2 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 3: By Hispanic/Latino Composition ---
cat("--- TABLE 3: By Hispanic/Latino Composition ---\n\n")
table3 <- bg_descriptive_table(genesee_desc, "hispanic_cat",
                               "Hispanic Composition")

table3 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 4: By Median Household Income ---
cat("--- TABLE 4: By Block Group Median Household Income ---\n\n")
table4 <- bg_descriptive_table(genesee_desc, "income_cat", "Income")

table4 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_pct_owner) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_pct_owner = round(mean_pct_owner * 100, 1)) %>%
  print(width = Inf)

cat("\n")


# --- Table 5: By Poverty Rate ---
cat("--- TABLE 5: By Block Group Poverty Rate ---\n\n")
table5 <- bg_descriptive_table(genesee_desc, "poverty_cat", "Poverty Rate")

table5 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 6: By Housing Age Profile ---
cat("--- TABLE 6: By Share of Pre-1950 Housing Stock ---\n\n")
table6 <- bg_descriptive_table(genesee_desc, "old_housing_cat",
                               "Pre-1950 Housing")

table6 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# =========================================================================
# CROSS-TABULATION: Race x Income (block group counts + mean EUI)
# This shows where racial and economic disadvantage overlap spatially
# =========================================================================

cat("--- TABLE 7: Mean EUI by Race Majority x Income (n block groups) ---\n\n")

cross_tab <- genesee_desc %>%
  filter(!is.na(race_majority), !is.na(income_cat)) %>%
  group_by(race_majority, income_cat) %>%
  summarize(
    n = n(),
    mean_eui = round(mean(eui_hat, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(cell = paste0(mean_eui, " (n=", n, ")")) %>%
  select(race_majority, income_cat, cell) %>%
  pivot_wider(names_from = income_cat, values_from = cell, values_fill = "—")

print(cross_tab, width = Inf)

cat("\n")


# =========================================================================
# OVERALL SUMMARY
# =========================================================================

cat("--- OVERALL GENESEE COUNTY BLOCK GROUP SUMMARY ---\n\n")
cat("Total block groups:", nrow(genesee_desc), "\n")
cat("  Mean estimated EUI:", round(mean(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  Median estimated EUI:", round(median(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  SD estimated EUI:", round(sd(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  Mean estimated heating consumption:",
    round(mean(genesee_desc$heat_hat, na.rm = TRUE), 1), "\n")
cat("  Mean median household income: $",
    format(round(mean(genesee_desc$median_hh_incomeE, na.rm = TRUE), 0),
           big.mark = ","), "\n")
cat("  Mean % pre-1950 housing:",
    round(mean(genesee_desc$pct_pre1950, na.rm = TRUE) * 100, 1), "%\n")
cat("  Mean % owner-occupied:",
    round(mean(genesee_desc$pct_owner, na.rm = TRUE) * 100, 1), "%\n\n")



###############################################################################
# ========================================================================== #
# STEP 4: BIVARIATE ANALYSIS (Pearson Correlations -- Table 2 replication)   #
# ========================================================================== #
###############################################################################

# Predicted Block Group Mean Annual Heating EUI
correlation_vars <- genesee_est %>%
  st_drop_geometry() %>%
  select(
    eui_hat, heat_hat,
    median_hh_incomeE, pct_poverty, pct_no_diploma, pct_bachelor, pct_associate,
    pct_graduate, pct_65plus, pct_white_hh, pct_black_hh, pct_hispanic_hh, pct_owner
  ) %>%
  drop_na()

# Pairwise correlations with EUI
cor_eui <- cor(correlation_vars$eui_hat,
               correlation_vars %>% select(-eui_hat, -heat_hat),
               use = "pairwise.complete.obs")

# Pairwise correlations with Heating Consumption
cor_heat <- cor(correlation_vars$heat_hat,
                correlation_vars %>% select(-eui_hat, -heat_hat),
                use = "pairwise.complete.obs")

# print correlation with EUI
print(round(cor_eui, 3))

# correlation with heating consumption
print(round(cor_heat, 3))

# significance testing
cor_test_results <- correlation_vars %>%
  select(-heat_hat) %>%
  pivot_longer(-eui_hat, names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarize(
    r       = cor(eui_hat, value, use = "complete.obs"),
    p_value = cor.test(eui_hat, value)$p.value,
    .groups = "drop"
  ) %>%
  mutate(sig = case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01  ~ "**",
    p_value < 0.05  ~ "*",
    TRUE            ~ ""
  ))

print(cor_test_results)


###############################################################################
# ========================================================================== #
# STEP 5: MAP RESULTS (EUI Quintiles -- Figures 5 & 6 replication)          #
# ========================================================================== #
###############################################################################

genesee_est <- genesee_est %>%
  mutate(
    eui_quintile  = ntile(eui_hat, 5),
    heat_quintile = ntile(heat_hat, 5)
  )
# Get Flint city boundary
flint_boundary <- tigris::places(state = "MI", year = 2020) %>%
  filter(NAME == "Flint")

# EUI Plot with City of Flint Highlighted
genesee_eui_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(eui_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = -1,
    name = "EUI Quintile",
    labels = c("1", "2", "3", "4", "5")
  ) +
  labs(
    title = "Estimated Residential Heating EUI by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS / 2020 RECS")
  ) +
  theme_minimal()

genesee_eui_plot

ggsave(
  plot = genesee_eui_plot,
  filename = "Project/Output/genesee_eui_cloropleth.png",
  dpi = 300,
  device = png,
)

# --- Income map ---
genesee_est <- genesee_est %>%
  mutate(income_quintile = ntile(median_hh_incomeE, 5))

genesee_income_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(income_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = 1,
    name = "Income Quintile",
    labels = c("1 (Lowest)", "2", "3", "4", "5 (Highest)")
  ) +
  labs(
    title = "Median Household Income by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS")
  ) +
  theme_minimal()

ggsave(
  plot = genesee_income_plot,
  filename = "Project/Output/genesee_income_choropleth.png",
  dpi = 300,
  device = png,
)

# --- Percent non-white map ---
race_vars <- c(
  total_pop   = "B02001_001",
  white_alone = "B02001_002"
)

genesee_race <- get_acs(
  geography = "block group",
  variables = race_vars,
  state     = "MI",
  county    = "Genesee",
  year      = acs_year,
  survey    = "acs5",
  output    = "wide",
  geometry  = FALSE
)

# Calculate percent non-white and join to spatial data
genesee_race <- genesee_race %>%
  mutate(pct_nonwhite = 1 - (white_aloneE / total_popE)) %>%
  select(GEOID, pct_nonwhite)

genesee_est <- genesee_est %>%
  left_join(genesee_race, by = "GEOID") %>%
  mutate(nonwhite_quintile = ntile(pct_nonwhite, 5))

# --- Percent non-white map ---
genesee_nonwhite_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(nonwhite_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = -1,
    name = "% Minority\nQuintile",
    labels = c("1 (Lowest)", "2", "3", "4", "5 (Highest)")
  ) +
  labs(
    title = "Minority Residents by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS")
  ) +
  theme_minimal()

ggsave(
  plot = genesee_nonwhite_plot,
  filename = "Project/Output/genesee_nonwhite_choropleth.png",
  dpi = 300,
  device = png,
)
),
race_majority = factor(race_majority,
                       levels = c("Majority White", "Majority Black",
                                  "No Majority")),

# Finer-grained: quartiles of % Black householders
pct_black_quartile = cut(
  pct_black_hh,
  breaks = c(-Inf, 0.10, 0.25, 0.50, Inf),
  labels = c("< 10% Black", "10-25% Black",
             "25-50% Black", "> 50% Black"),
  right = TRUE
),

# -----------------------------------------------------------------
# HISPANIC/LATINO COMPOSITION
# Hispanic populations in Genesee County may be small, so use a
# binary split rather than quartiles
# -----------------------------------------------------------------

hispanic_cat = case_when(
  pct_hispanic_hh > 0.10 ~ "> 10% Hispanic",
  TRUE                   ~ "<= 10% Hispanic"
),
hispanic_cat = factor(hispanic_cat,
                      levels = c("<= 10% Hispanic", "> 10% Hispanic")),

# -----------------------------------------------------------------
# MEDIAN HOUSEHOLD INCOME CATEGORIES
# Using thresholds relevant to Genesee County / Flint context
# -----------------------------------------------------------------

income_cat = cut(
  median_hh_incomeE,
  breaks = c(-Inf, 25000, 40000, 60000, 80000, Inf),
  labels = c("< $25,000", "$25,000-$39,999", "$40,000-$59,999",
             "$60,000-$79,999", "$80,000+"),
  right = FALSE
),

# -----------------------------------------------------------------
# POVERTY RATE CATEGORIES
# -----------------------------------------------------------------

poverty_cat = cut(
  pct_poverty,
  breaks = c(-Inf, 0.10, 0.20, 0.30, Inf),
  labels = c("< 10%", "10-20%", "20-30%", "> 30%"),
  right = TRUE
),

# -----------------------------------------------------------------
# HOUSING AGE PROFILE (share pre-1950)
# -----------------------------------------------------------------

old_housing_cat = cut(
  pct_pre1950,
  breaks = c(-Inf, 0.25, 0.50, 0.75, Inf),
  labels = c("< 25% Pre-1950", "25-50% Pre-1950",
             "50-75% Pre-1950", "> 75% Pre-1950"),
  right = TRUE
)
)


# =========================================================================
# HELPER FUNCTION: Block-group-level descriptive table
#
# Since these are already block-group estimates (not survey microdata),
# we use simple unweighted statistics. Each row is one block group.
# =========================================================================

bg_descriptive_table <- function(data, group_var, group_label) {
  
  group_sym <- sym(group_var)
  
  data %>%
    filter(!is.na(!!group_sym)) %>%
    group_by(!!group_sym) %>%
    summarize(
      n_block_groups = n(),
      
      # EUI
      eui_mean   = mean(eui_hat, na.rm = TRUE),
      eui_median = median(eui_hat, na.rm = TRUE),
      eui_sd     = sd(eui_hat, na.rm = TRUE),
      eui_min    = min(eui_hat, na.rm = TRUE),
      eui_max    = max(eui_hat, na.rm = TRUE),
      
      # Heating consumption
      heat_mean   = mean(heat_hat, na.rm = TRUE),
      heat_median = median(heat_hat, na.rm = TRUE),
      heat_sd     = sd(heat_hat, na.rm = TRUE),
      
      # Context variables (means across block groups)
      mean_pct_pre1950  = mean(pct_pre1950, na.rm = TRUE),
      mean_pct_owner    = mean(pct_owner, na.rm = TRUE),
      mean_median_income = mean(median_hh_incomeE, na.rm = TRUE),
      
      .groups = "drop"
    ) %>%
    mutate(grouping = group_label) %>%
    rename(subgroup = !!group_sym)
}


# =========================================================================
# GENERATE TABLES
# =========================================================================

cat("============================================================\n")
cat("  DESCRIPTIVE STATISTICS: Estimated EUI by Block Group\n")
cat("  Characteristics — Genesee County, MI\n")
cat("============================================================\n\n")
cat("  Unit of analysis: Census block group\n")
cat("  Total block groups:", nrow(genesee_desc), "\n\n")


# --- Table 1: By Racial Majority ---
cat("--- TABLE 1: By Racial Majority of Block Group ---\n\n")
table1 <- bg_descriptive_table(genesee_desc, "race_majority", "Race Majority")

table1 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd, eui_min, eui_max,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, eui_min, eui_max, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 2: By % Black Householders (quartiles) ---
cat("--- TABLE 2: By Percent Black Householders ---\n\n")
table2 <- bg_descriptive_table(genesee_desc, "pct_black_quartile",
                               "% Black Householders")

table2 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 3: By Hispanic/Latino Composition ---
cat("--- TABLE 3: By Hispanic/Latino Composition ---\n\n")
table3 <- bg_descriptive_table(genesee_desc, "hispanic_cat",
                               "Hispanic Composition")

table3 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 4: By Median Household Income ---
cat("--- TABLE 4: By Block Group Median Household Income ---\n\n")
table4 <- bg_descriptive_table(genesee_desc, "income_cat", "Income")

table4 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_pct_owner) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_pct_owner = round(mean_pct_owner * 100, 1)) %>%
  print(width = Inf)

cat("\n")


# --- Table 5: By Poverty Rate ---
cat("--- TABLE 5: By Block Group Poverty Rate ---\n\n")
table5 <- bg_descriptive_table(genesee_desc, "poverty_cat", "Poverty Rate")

table5 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_pct_pre1950, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_pct_pre1950 = round(mean_pct_pre1950 * 100, 1),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# --- Table 6: By Housing Age Profile ---
cat("--- TABLE 6: By Share of Pre-1950 Housing Stock ---\n\n")
table6 <- bg_descriptive_table(genesee_desc, "old_housing_cat",
                               "Pre-1950 Housing")

table6 %>%
  select(subgroup, n_block_groups,
         eui_mean, eui_median, eui_sd,
         heat_mean, mean_median_income) %>%
  mutate(across(c(eui_mean, eui_median, eui_sd, heat_mean),
                ~ round(., 1)),
         mean_median_income = round(mean_median_income, 0)) %>%
  print(width = Inf)

cat("\n")


# =========================================================================
# CROSS-TABULATION: Race x Income (block group counts + mean EUI)
# This shows where racial and economic disadvantage overlap spatially
# =========================================================================

cat("--- TABLE 7: Mean EUI by Race Majority x Income (n block groups) ---\n\n")

cross_tab <- genesee_desc %>%
  filter(!is.na(race_majority), !is.na(income_cat)) %>%
  group_by(race_majority, income_cat) %>%
  summarize(
    n = n(),
    mean_eui = round(mean(eui_hat, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(cell = paste0(mean_eui, " (n=", n, ")")) %>%
  select(race_majority, income_cat, cell) %>%
  pivot_wider(names_from = income_cat, values_from = cell, values_fill = "—")

print(cross_tab, width = Inf)

cat("\n")


# =========================================================================
# OVERALL SUMMARY
# =========================================================================

cat("--- OVERALL GENESEE COUNTY BLOCK GROUP SUMMARY ---\n\n")
cat("Total block groups:", nrow(genesee_desc), "\n")
cat("  Mean estimated EUI:", round(mean(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  Median estimated EUI:", round(median(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  SD estimated EUI:", round(sd(genesee_desc$eui_hat, na.rm = TRUE), 1), "\n")
cat("  Mean estimated heating consumption:",
    round(mean(genesee_desc$heat_hat, na.rm = TRUE), 1), "\n")
cat("  Mean median household income: $",
    format(round(mean(genesee_desc$median_hh_incomeE, na.rm = TRUE), 0),
           big.mark = ","), "\n")
cat("  Mean % pre-1950 housing:",
    round(mean(genesee_desc$pct_pre1950, na.rm = TRUE) * 100, 1), "%\n")
cat("  Mean % owner-occupied:",
    round(mean(genesee_desc$pct_owner, na.rm = TRUE) * 100, 1), "%\n\n")



###############################################################################
# ========================================================================== #
# STEP 4: BIVARIATE ANALYSIS (Pearson Correlations -- Table 2 replication)   #
# ========================================================================== #
###############################################################################

# Predicted Block Group Mean Annual Heating EUI
correlation_vars <- genesee_est %>%
  st_drop_geometry() %>%
  select(
    eui_hat, heat_hat,
    median_hh_incomeE, pct_poverty, pct_no_diploma, pct_bachelor, pct_associate,
    pct_graduate, pct_65plus, pct_white_hh, pct_black_hh, pct_hispanic_hh, pct_owner
  ) %>%
  drop_na()

# Pairwise correlations with EUI
cor_eui <- cor(correlation_vars$eui_hat,
               correlation_vars %>% select(-eui_hat, -heat_hat),
               use = "pairwise.complete.obs")

# Pairwise correlations with Heating Consumption
cor_heat <- cor(correlation_vars$heat_hat,
                correlation_vars %>% select(-eui_hat, -heat_hat),
                use = "pairwise.complete.obs")

# print correlation with EUI
print(round(cor_eui, 3))

# correlation with heating consumption
print(round(cor_heat, 3))

# significance testing
cor_test_results <- correlation_vars %>%
  select(-heat_hat) %>%
  pivot_longer(-eui_hat, names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarize(
    r       = cor(eui_hat, value, use = "complete.obs"),
    p_value = cor.test(eui_hat, value)$p.value,
    .groups = "drop"
  ) %>%
  mutate(sig = case_when(
    p_value < 0.001 ~ "***",
    p_value < 0.01  ~ "**",
    p_value < 0.05  ~ "*",
    TRUE            ~ ""
  ))

print(cor_test_results)


###############################################################################
# ========================================================================== #
# STEP 5: MAP RESULTS (EUI Quintiles -- Figures 5 & 6 replication)          #
# ========================================================================== #
###############################################################################

genesee_est <- genesee_est %>%
  mutate(
    eui_quintile  = ntile(eui_hat, 5),
    heat_quintile = ntile(heat_hat, 5)
  )
# Get Flint city boundary
flint_boundary <- tigris::places(state = "MI", year = 2020) %>%
  filter(NAME == "Flint")

# EUI Plot with City of Flint Highlighted
genesee_eui_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(eui_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = -1,
    name = "EUI Quintile",
    labels = c("1", "2", "3", "4", "5")
  ) +
  labs(
    title = "Estimated Residential Heating EUI by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS / 2020 RECS")
  ) +
  theme_minimal()

genesee_eui_plot

ggsave(
  plot = genesee_eui_plot,
  filename = "Project/Output/genesee_eui_cloropleth.png",
  dpi = 300,
  device = png,
)

# --- Income map ---
genesee_est <- genesee_est %>%
  mutate(income_quintile = ntile(median_hh_incomeE, 5))

genesee_income_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(income_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = 1,
    name = "Income Quintile",
    labels = c("1 (Lowest)", "2", "3", "4", "5 (Highest)")
  ) +
  labs(
    title = "Median Household Income by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS")
  ) +
  theme_minimal()

ggsave(
  plot = genesee_income_plot,
  filename = "Project/Output/genesee_income_choropleth.png",
  dpi = 300,
  device = png,
)

# --- Percent non-white map ---
race_vars <- c(
  total_pop   = "B02001_001",
  white_alone = "B02001_002"
)

genesee_race <- get_acs(
  geography = "block group",
  variables = race_vars,
  state     = "MI",
  county    = "Genesee",
  year      = acs_year,
  survey    = "acs5",
  output    = "wide",
  geometry  = FALSE
)

# Calculate percent non-white and join to spatial data
genesee_race <- genesee_race %>%
  mutate(pct_nonwhite = 1 - (white_aloneE / total_popE)) %>%
  select(GEOID, pct_nonwhite)

genesee_est <- genesee_est %>%
  left_join(genesee_race, by = "GEOID") %>%
  mutate(nonwhite_quintile = ntile(pct_nonwhite, 5))

# --- Percent non-white map ---
genesee_nonwhite_plot <- ggplot(genesee_est) +
  geom_sf(aes(fill = factor(nonwhite_quintile)), color = "white", size = 0.1) +
  geom_sf(data = flint_boundary, fill = NA, color = "black", linewidth = 0.8) +
  scale_fill_brewer(
    palette = "RdYlGn", direction = -1,
    name = "% Minority\nQuintile",
    labels = c("1 (Lowest)", "2", "3", "4", "5 (Highest)")
  ) +
  labs(
    title = "Minority Residents by Census Block Group",
    subtitle = paste0("Genesee County, MI -- ", acs_year - 4, "-", acs_year, " ACS")
  ) +
  theme_minimal()

ggsave(
  plot = genesee_nonwhite_plot,
  filename = "Project/Output/genesee_nonwhite_choropleth.png",
  dpi = 300,
  device = png,
)

