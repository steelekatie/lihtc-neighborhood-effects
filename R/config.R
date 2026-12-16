# LIHTC final project
# Shared settings, sourced at the top of each script
# run scripts from the R/ folder

# PATHS ---------------------------------------------------------------
raw_dir <- "../data/raw"
processed_dir <- "../data/processed"
out_dir <- "../output"

# DATA ----------------------------------------------------------------
# states w/ poor LIHTC construction-type reporting, dropped entirely
# (from LIHTC tracts in 01 and from ACS pulls in 00)
excluded_states <- c("TX", "DE", "IL", "NE", "MD", "IN", "GA")

# DESIGN (02 and rematch) ---------------------------------------------
caliper_rg <- 0.5 # caliper width, SDs of logit propensity score
caliper_penalty <- 1000 # penalty per SD outside caliper
n_keep <- 100 # nearest controls kept per treated tract (pruning)
no_value_groups <- 5 # within-metro home-value quintiles
no_renter_groups <- 3 # within-metro renter-share tertiles

# matching covariates (2010 ACS)
cov_names <- c("pop_10", "med_hh_inc_10", "pov_rate_10",
               "pct_nh_white_10", "pct_nh_black_10", "pct_hispanic_10",
               "pct_renter_10", "vacancy_rate_10",
               "pct_pre1950_10", "pct_post2000_10",
               "pct_ba_plus_10", "med_home_value_10", "owner_units_10",
               "owner_med_inc_10", "owner_recent_share_10")

# ANALYSIS (03, 04 and rematch) ---------------------------------------
# primary outcome first (home value)
outcome_names <- c("home_value_change", "owner_units_change",
                   "owner_inc_change", "owner_mover_change")

# subgroups by treated tract's within-metro home-value quintile
groups <- c("All sets", "Lower-value (Q1-2)", "Higher-value (Q3-5)")
