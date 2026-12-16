# 00 LIHTC final project
# Pull ACS 5-yr tract estimates and 2010 tract boundaries

# Does not need to be re-run
# Saves ACS pulls and tract boundaries to data/raw/

# Outputs:
# acs_2010.rds: ACS 2006 - 2010
# acs_2019.rds: ACS 2015 - 2019
# tract_geo_2010.rds: 2010 tract boundaries, for 05 adjacency check

# SETUP ---------------------------------------------------------------
library(tidycensus)
library(tigris)
library(sf)

# filepaths and excluded_states
source("config.R")


# ACS VARIABLES -------------------------------------------------------
# both use 2010 tract boundaries, same as HUD
acs_vars <- c(
  pop = "B01003_001",
  med_hh_inc = "B19013_001", # 2019 outcome
  pov_universe = "B17001_001", # denom
  pov_below = "B17001_002",
  race_total = "B03002_001", # denom
  nh_white = "B03002_003",
  nh_black = "B03002_004",
  hispanic = "B03002_012",
  occ_units = "B25003_001", # denom
  owner_units = "B25003_002",
  renter_units = "B25003_003",
  total_units = "B25002_001", # denom
  vacant_units = "B25002_003",
  med_home_value = "B25077_001", # 2019 outcome
  owner_med_inc = "B25119_002", # 2019 outcome
  # yr owner moved in (for turnover outcome)
  owner_moved_total = "B25038_002", # 2019 outcome
  owner_moved_c1 = "B25038_003",
  owner_moved_c2 = "B25038_004",
  edu_total = "B15002_001"
)

# needed to use by gender because of 2010->2019 educ coding diffs
edu_ba_plus <- c(
  m_ba = "B15002_015", m_ma = "B15002_016",
  m_prof = "B15002_017", m_phd = "B15002_018",
  f_ba = "B15002_032", f_ma = "B15002_033",
  f_prof = "B15002_034", f_phd = "B15002_035"
)

# yr structure built for housing age
# median yr built (B25035) is top/bottom-coded to NA so used full breaks
built_vars_2010 <- c(
  built_total = "B25034_001",
  built_2005_later = "B25034_002",
  built_2000_2004 = "B25034_003",
  built_1940_1949 = "B25034_009",
  built_1939_earlier = "B25034_010"
)

# SAVE ----------------------------------------------------------------
acs_2010 <- get_acs(geography = "tract",
                    state = setdiff(c(state.abb, "DC"), excluded_states),
                    year = 2010,
                    survey = "acs5",
                    output = "wide",
                    variables = c(acs_vars, edu_ba_plus, built_vars_2010))
saveRDS(acs_2010, file.path(raw_dir, "acs_2010.rds"))

acs_2019 <- get_acs(geography = "tract",
                    state = setdiff(c(state.abb, "DC"), excluded_states),
                    year = 2019,
                    survey = "acs5",
                    output = "wide",
                    variables = c(acs_vars, edu_ba_plus)) # don't need home age

saveRDS(acs_2019, file.path(raw_dir, "acs_2019.rds"))


# TRACT BOUNDARIES ----------------------------------------------------
# 2010 cartographic boundary files, same states as ACS pulls
pieces <- list()
for (st in setdiff(c(state.abb, "DC"), excluded_states)) {
  tr <- tracts(state = st, year = 2010, cb = TRUE, progress_bar = FALSE)
  # 2010 files label tracts GEO_ID ("1400000US" + 11-digit GEOID)
  if ("GEOID10" %in% names(tr)) {
    tr$GEOID <- tr$GEOID10
  } else {
    tr$GEOID <- substr(tr$GEO_ID, 10, 20)
  }
  pieces[[st]] <- tr[, "GEOID"]
}
tract_geo <- do.call(rbind, pieces)

# albers equal-area projection (meters), for distances
tract_geo <- st_transform(tract_geo, 5070)
# xz compression keeps the file under github's 50 MB warning size
saveRDS(tract_geo, file.path(raw_dir, "tract_geo_2010.rds"), compress = "xz")
