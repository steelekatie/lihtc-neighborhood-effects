# 01 LIHTC final project
# Build tract-level data set

# Inputs:
# LIHTCPUB.xlsx: HUD LIHTC database
# list1.xls: census metro delineation from Feb 2013
# acs_2010.rds
# acs_2019.rds

# Outputs:
# lihtc_treated_tracts.rds: list of all treated tracts
# covariates.rds: treatment, metro, and pre-period covars for matching
# outcomes.rds: outcome changes
# -- outcomes ignored until later stage in pipeline

# SETUP ---------------------------------------------------------------
library(readxl)
library(dplyr)

# filepaths and excluded_states
source("config.R")
dir.create(processed_dir, showWarnings = FALSE)

# Treated: new construction completed 2011-2013
# Full window: 2000 - 2019
treat_years <- 2011:2013
window_years <- 2000:2019

# min tract size filter
min_population <- 500
min_owner_units <- 50


# TREATMENT DEF'N ------------------------------------------------------
# read hud db
projects <- read_excel(file.path(raw_dir, "LIHTCPUB.xlsx"), col_types = "text")

projects <- projects %>%
  mutate(
    yr_pis = as.integer(yr_pis),
    type = as.integer(type),
    tract = fips2010
  )

# HUD codes unknown years 8888 / 9999
projects <- projects %>%
  mutate(yr_known = !is.na(yr_pis) & yr_pis < 8888)

# some projects have no tract
projects <- projects %>%
  mutate(tract_known = grepl("^[0-9]{11}$", tract))

# count to see how big an issue it is
nrow(projects)
# no usable tract but completed proj in window
sum(!projects$tract_known &
      projects$yr_known &
      projects$yr_pis %in% window_years)

# flag each project as treat/control
projects <- projects %>%
  mutate(
    # project inside 2011-13
    in_treat_years = yr_known & yr_pis %in% treat_years,
    # type == 1 -> new construction
    is_treat_nc = in_treat_years & !is.na(type) & type == 1,
    # activity in window, outside treatment yrs (exclude)
    outside_treat = yr_known &
      yr_pis %in% window_years & !(yr_pis %in% treat_years)
  )

# 1 row per tract
tract_lihtc <- projects %>%
  filter(tract_known) %>%
  group_by(tract) %>%
  summarise(
    state = first(proj_st),
    n_treat_nc = sum(is_treat_nc),
    n_treat_any = sum(in_treat_years),
    n_outside_treat = sum(outside_treat),
    any_unknown_year = any(!yr_known),
    any_window = any(yr_known & yr_pis %in% window_years),
    .groups = "drop"
  )

# Assign each LIHTC tract to a group:

tract_lihtc <- tract_lihtc %>%
  mutate(
    group = case_when(
      # Treated: >= 1 project completed 2011-13; new construction;
      # no project completed 2000-10 or 2014-19; no undated project
      n_treat_nc >= 1 & n_treat_nc == n_treat_any &
        n_outside_treat == 0 & !any_unknown_year ~ "treated",

      # Excluded: any other LIHTC activity 2000 - 2019,
      # or an undated project
      any_window | any_unknown_year ~ "excluded",

      # Rest can be kept as potential controls
      TRUE ~ "pre2000_only"
    )
  )

# drop states w/ bad project reporting
tract_lihtc <- tract_lihtc %>%
  filter(!(state %in% excluded_states))

# assign treat
treated <- tract_lihtc %>% filter(group == "treated")
nrow(treated)

# all treated tracts (before metro and size filters) - save
saveRDS(treated["tract"],file.path(processed_dir,
                                   "lihtc_treated_tracts.rds"))

# tracts that can't be controls
# (LIHTC activity 2000 - 2019 or unknown yr)
excluded_tracts <- tract_lihtc$tract[tract_lihtc$group == "excluded"]


# ACS 5-YEAR ESTIMATES ------------------------------------------------------

# pulled in 00_pull_acs.R
acs_2010 <- readRDS(file.path(raw_dir, "acs_2010.rds"))
acs_2019 <- readRDS(file.path(raw_dir, "acs_2019.rds"))


# METRO ASSIGNMENTS ------------------------------------------------------
# load Feb 2013 census delineation file
delin <- read_excel(file.path(raw_dir, "list1.xls"), skip = 2)

# Used Claude for this pull
county_to_metro <- delin %>%
  filter(`Metropolitan/Micropolitan Statistical Area` ==
           "Metropolitan Statistical Area") %>%
  transmute(
    county = paste0(sprintf("%02d", as.integer(`FIPS State Code`)),
                    sprintf("%03d", as.integer(`FIPS County Code`))),
    cbsa = `CBSA Code`
  )


# BUILD DF -----------------------------------------------------------------

# derive vars from 1 yr of ACS
build_vars <- function(acs) {
  acs %>%
    transmute(
      GEOID,
      pop = popE,
      med_hh_inc = med_hh_incE,
      pov_rate = pov_belowE / pov_universeE,
      pct_nh_white = nh_whiteE / race_totalE,
      pct_nh_black = nh_blackE / race_totalE,
      pct_hispanic = hispanicE / race_totalE,
      pct_renter = renter_unitsE / occ_unitsE,
      vacancy_rate = vacant_unitsE / total_unitsE,
      owner_units = owner_unitsE,
      med_home_value = med_home_valueE,
      owner_med_inc = owner_med_incE,
      owner_moved_total = owner_moved_totalE,
      owner_moved_c1 = owner_moved_c1E,
      owner_moved_c2 = owner_moved_c2E,
      # BA or higher, by sex (see edu_ba_plus in 00_pull_acs.R)
      pct_ba_plus = (m_baE + m_maE + m_profE + m_phdE +
                     f_baE + f_maE + f_profE + f_phdE) / edu_totalE
    )
}

# ADJUSTMENTS -------
# build variables for both
df10 <- build_vars(acs_2010)
df19 <- build_vars(acs_2019)

# housing age calc for 2010 only
df10$pct_pre1950_10 <- ((acs_2010$built_1940_1949E +
                               acs_2010$built_1939_earlierE) /
                               acs_2010$built_totalE)
df10$pct_post2000_10 <- ((acs_2010$built_2005_laterE +
                                acs_2010$built_2000_2004E) /
                                acs_2010$built_totalE)

# recent mover share among owners
# 10: moved in 2005 or later (cat 1)
df10$owner_recent_share <- df10$owner_moved_c1 / df10$owner_moved_total
# 19: moved in 2015 or later (cat 1 + 2)
df19$owner_recent_share <- ((df19$owner_moved_c1 + df19$owner_moved_c2) /
                             df19$owner_moved_total)

# flag top and bottom coded home values (diff for 2010 and 19)
df10$value_coded <- (df10$med_home_value >= 1000001 |
                      df10$med_home_value <= 9999)
df19$value_coded <- (df19$med_home_value >= 2000001 |
                      df19$med_home_value <= 9999)

# combine pulls
tracts <- df10 %>%
  inner_join(df19, by = "GEOID", suffix = c("_10", "_19")) %>%
  mutate(county = substr(GEOID, 1, 5))


# treatment status
tracts <- tracts %>%
  filter(!(GEOID %in% excluded_tracts)) %>%
  mutate(treat = as.integer(GEOID %in% treated$tract))

# attach metro areas
tracts <- tracts %>%
  inner_join(county_to_metro, by = "county")

# drop non-metro and metros w/ no treated tracts
metros_with_treated <- unique(tracts$cbsa[tracts$treat == 1])
tracts <- tracts %>% filter(cbsa %in% metros_with_treated)

# size and data quality filters
n_before <- table(tracts$treat)
tracts <- tracts %>%
  filter(
    pop_10 >= min_population,
    owner_units_10 >= min_owner_units,
    !is.na(med_home_value_10), !is.na(med_home_value_19),
    !value_coded_10, !value_coded_19
  )

# ntracts before/after filters
print(rbind(before = n_before, after = table(tracts$treat)))

# save covariates (pre-treat period)
covariates <- tracts %>%
  select(GEOID, cbsa, treat,
         pop_10, med_hh_inc_10, pov_rate_10,
         pct_nh_white_10, pct_nh_black_10,
         pct_hispanic_10, pct_renter_10,
         vacancy_rate_10, pct_pre1950_10,
         pct_post2000_10, pct_ba_plus_10,
         med_home_value_10, owner_units_10,
         owner_med_inc_10, owner_recent_share_10)

# CHECK -------
# check missing values by covariate and group
cov_cols <- setdiff(names(covariates), c("GEOID", "cbsa", "treat"))
missing_by_group <- data.frame(variable = cov_cols,
                               control = NA, treated = NA)
for (i in seq_along(cov_cols)) {
  v <- cov_cols[i]
  missing_by_group$control[i] <- sum(is.na(covariates[[v]][covariates$treat == 0]))
  missing_by_group$treated[i] <- sum(is.na(covariates[[v]][covariates$treat == 1]))
}
# missing by covar:
print(missing_by_group[order(-missing_by_group$control), ], row.names = FALSE)

# drop tracts w/ any missing covariate
complete <- complete.cases(covariates)
#sum(!complete)
covariates <- covariates[complete, ]

# SAVE --------------------------------------------------------------------
# covars (no outcomes)
saveRDS(covariates, file.path(processed_dir, "covariates.rds"))


# outcomes -- changes btwn 2010 to 2019 ACS
# home value and owner income changes are on log scale
outcomes <- tracts %>%
  filter(GEOID %in% covariates$GEOID) %>%
  transmute(
    GEOID,
    #primary
    home_value_change = log(med_home_value_19) - log(med_home_value_10),
    owner_units_change = owner_units_19 - owner_units_10,
    owner_inc_change = log(owner_med_inc_19) - log(owner_med_inc_10),
    owner_mover_change = owner_recent_share_19 - owner_recent_share_10
  )

saveRDS(outcomes, file.path(processed_dir, "outcomes.rds"))

# final tracts for analysis
print(table(treat = covariates$treat))
n_distinct(covariates$cbsa) #n metros
