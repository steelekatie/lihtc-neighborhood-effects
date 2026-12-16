# 05 LIHTC final project
# Robustness check: rematch without any controls that border a LIHTC tract

# Reads in:
# design_data.rds: data after overlap trimming, from 02
# matched_sets.rds: main k = 2 matched sets, from 02
# outcomes.rds: from 01
# lihtc_treated_tracts.rds: all 641 treated tracts (before filters), from 01
# tract_geo_2010.rds: 2010 tract boundaries, from 00

# checks interference (SUTVA)
# reruns the 02 match w/ bordering tracts removed from the control pool,
# then the 03 analyses on the new matched sets
# tracts "border" if their boundaries are w/in 100 m

# SETUP ---------------------------------------------------------------
library(dplyr)
library(sf)
library(OSTools)

# paths, design settings, cov_names, outcome_names, and groups
source("config.R")
# att_estimate(), m_pval()
source("functions.R")

design_data <- readRDS(file.path(processed_dir, "design_data.rds"))
datatemp <- design_data$datatemp
Xmat <- design_data$Xmat

matched_main <- readRDS(file.path(processed_dir, "matched_sets.rds"))
outcomes <- readRDS(file.path(processed_dir, "outcomes.rds"))
lihtc_tracts <- readRDS(file.path(processed_dir, "lihtc_treated_tracts.rds"))$tract
tract_geo <- readRDS(file.path(raw_dir, "tract_geo_2010.rds"))


# MAIN DESIGN CHECK: control tract dist -> treat ------------------------------
# for each control in the main match: distance to its own treated tract
# (centroid to centroid, miles) and whether the 2 tracts border
main_poly <- tract_geo[match(matched_main$GEOID, tract_geo$GEOID), ]
main_cent <- st_centroid(main_poly)

control_rows <- which(matched_main$treatment == 0)
miles <- rep(NA, length(control_rows))
borders_own <- rep(NA, length(control_rows))
for (k in 1:length(control_rows)) {
  c_row <- control_rows[k]
  t_row <- which(matched_main$mset == matched_main$mset[c_row] &
                   matched_main$treatment == 1)
  miles[k] <- as.numeric(st_distance(main_cent[c_row, ],
                                     main_cent[t_row, ])) / 1609.34
  borders_own[k] <- as.numeric(st_distance(main_poly[c_row, ],
                                           main_poly[t_row, ])) < 100
}

# median miles from control to its treated tract
median(miles)
# share of controls bordering their own treated tract
mean(borders_own)


# CONTROLS BORDERING LIHTC TRACT -------------------------------------
# candidate controls: untreated tracts left after 02 overlap trimming
cand_poly <- tract_geo[tract_geo$GEOID %in%
                         datatemp$GEOID[datatemp$treatment == 0], ]
lihtc_poly <- tract_geo[tract_geo$GEOID %in% lihtc_tracts, ]

# widen each LIHTC tract by 100 m and find candidates that touch it
near <- st_intersects(cand_poly, st_buffer(lihtc_poly, dist = 100))
adjacent_controls <- cand_poly$GEOID[lengths(near) > 0]

# candidate controls bordering a LIHTC tract (n and share)
length(adjacent_controls)
length(adjacent_controls) / nrow(cand_poly)


# REMATCH: same as 02, without bordering -------------------------
# drop bordering controls
drop_adjacent <- datatemp$treatment == 0 & datatemp$GEOID %in% adjacent_controls
datatemp <- datatemp[!drop_adjacent, ]
Xmat <- Xmat[!drop_adjacent, ]

# k = 2 without replacement needs >= 2 controls per treated
# drop treated tracts in metros that are now lacking that
metro_counts <- table(datatemp$cbsa, datatemp$treatment)
short_metros <- rownames(metro_counts)[metro_counts[, "0"] < 2 * metro_counts[, "1"]]
drop_short <- datatemp$treatment == 1 & datatemp$cbsa %in% short_metros
datatemp <- datatemp[!drop_short, ]
Xmat <- Xmat[!drop_short, ]

# treated tracts dropped
sum(drop_short)

rownames(datatemp) <- seq(1, nrow(datatemp), 1)
rownames(Xmat) <- seq(1, nrow(datatemp), 1)

# distance, caliper, labels and pruning as in 02
Xmatmahal <- Xmat[, cov_names]
distmat <- maha.dense(datatemp$treatment, Xmatmahal,
                      exact = datatemp$cbsa, matrix = TRUE)
distmat <- add.caliper(distmat,
                       datatemp$treatment,
                       datatemp$logit_ps,
                       rg = caliper_rg,
                       stdev = TRUE,
                       penalty = caliper_penalty,
                       constant = FALSE)
rownames(distmat) <- rownames(datatemp)[as.numeric(rownames(distmat))]
colnames(distmat) <- rownames(datatemp)[as.numeric(colnames(distmat))]

for (i in 1:nrow(distmat)) {
  row <- distmat[i, ]
  finite <- row[is.finite(row)]
  if (length(finite) > n_keep) {
    cutoff <- sort(finite)[n_keep]
    row[row > cutoff] <- Inf
    distmat[i, ] <- row
  }
}

result <- match.os(datatemp$treatment, distmat, datatemp,
                   fine = datatemp$fine_group, ncontrol = 2)
matcheddata <- result$data

# check no matched control borders a LIHTC tract
stopifnot(!any(matcheddata$GEOID[matcheddata$treatment == 0] %in%
                 adjacent_controls))

# check balance
Xmat_matched <- Xmat[as.numeric(rownames(matcheddata)), ]
balance <- balance.check(Xmat, Xmat_matched,
                         datatemp$treatment,
                         matcheddata$treatment)
round(balance, 3)[, 4:5]

# largest abs SMD
max(abs(balance[, 4]))

# fine balance: controls should = 2 x treated in every category
table(matcheddata$fine_group, matcheddata$treatment)


# ANALYSIS: same as 03 ------------------------------------------------
# merge outcomes back to matched data
for (v in outcome_names) {
  matcheddata[[v]] <- outcomes[[v]][match(matcheddata$GEOID, outcomes$GEOID)]
}

# subgroup of each set = its treated tract's metro home-value quintile
treated_units <- matcheddata[matcheddata$treatment == 1, ]
matcheddata$set_value_group <-
  treated_units$value_group[match(matcheddata$mset, treated_units$mset)]
matcheddata$subgroup <- groups[3]
matcheddata$subgroup[matcheddata$set_value_group %in% c(1, 2)] <- groups[2]

# sets with any tract missing owner income, dropped for that outcome only
missing_sets <- unique(matcheddata$mset[!is.finite(matcheddata$owner_inc_change)])
matcheddata$inc_complete <- !(matcheddata$mset %in% missing_sets)

rematch_results <- data.frame()
for (i in 1:length(outcome_names)) {
  for (g in groups) {
    # pick sets for this subgroup
    mdata <- matcheddata
    if (g != "All sets") {
      mdata <- mdata[mdata$subgroup == g, ]
    }
    if (outcome_names[i] == "owner_inc_change") {
      mdata <- mdata[mdata$inc_complete, ] # complete sets only here
    }
    mdata$outcome <- mdata[[outcome_names[i]]]

    #ATT
    est <- att_estimate(mdata)

    # M-test, both directions
    p_greater <- m_pval(mdata, 1, "greater")
    p_less <- m_pval(mdata, 1, "less")
    alternative <- "greater"
    if (p_less < p_greater) {
      alternative <- "less"
    }
    p_two <- min(1, 2 * min(p_greater, p_less))

    # Gamma for significant results: one-sided at 0.025
    gamma_val <- NA
    if (p_two < 0.05) {
      gamma_val <- 1
      while (m_pval(mdata, gamma_val + 0.01, alternative) < 0.025 &
             gamma_val < 10) {
        gamma_val <- gamma_val + 0.01
      }
    }

    rematch_results <- rbind(rematch_results,
                             data.frame(outcome = outcome_names[i],
                                        subgroup = g,
                                        sets = est$sets,
                                        att = est$att,
                                        ci_low = est$att - 1.96 * est$sd_att,
                                        ci_high = est$att + 1.96 * est$sd_att,
                                        p_two = p_two,
                                        Gamma = gamma_val))
  }
}

# rematch results
rematch_results

# owner-occupied units in higher-value tracts - main findings
rematch_results[rematch_results$outcome == "owner_units_change" &
                  rematch_results$subgroup == groups[3], ]
