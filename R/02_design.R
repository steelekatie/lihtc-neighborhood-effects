# 02 LIHTC final project
# Matching design and balance

# Reads in:
# covariates.rds (without any outcomes)

# Outputs:
# matched_sets.rds: k = 2 matched sets, covars only
# balance_k2.rds: balance for k = 2
# design_data.rds: data after overlap trimming, for 05 rematch

# Chosen design:
# k = 2 matching with rank-based Mahalanobis distance
# exact match witin metro + soft caliper 0.5 SD propensity penalty
# fine balance on within-metro home value x renter share

# SETUP ---------------------------------------------------------------
library(dplyr)
library(OSTools)

# filepaths
# design settings: caliper, pruning, fine balance groups
# cov_names
source("config.R")

covariates <- readRDS(file.path(processed_dir, "covariates.rds"))


# PREP ----------------------------------------------------------------
# within-metro home-value quintile (1 = lowest) and renter-share tertile
covariates <- covariates %>%
  group_by(cbsa) %>%
  mutate(value_group = ntile(med_home_value_10, no_value_groups),
         renter_group = ntile(pct_renter_10, no_renter_groups)) %>%
  ungroup()

# fine balance categories: value quintile x renter tertile
covariates$fine_group <- paste0("v", covariates$value_group,
                                "_r", covariates$renter_group)

# enforced sort, treated first then by metro,
# for consistent distance + match + caliper df
datatemp <- covariates %>%
  arrange(desc(treat), cbsa) %>%
  as.data.frame()


# PROPENSITY SCORE AND OVERLAP ----------------------------------------
# dollar amounts and population logged for model
propscore_model <- glm(treat ~ log(pop_10) + log(med_hh_inc_10) + pov_rate_10 +
                         pct_nh_white_10 + pct_nh_black_10 + pct_hispanic_10 +
                         pct_renter_10 + vacancy_rate_10 +
                         pct_pre1950_10 + pct_post2000_10 +
                         pct_ba_plus_10 + log(med_home_value_10) + owner_units_10 +
                         log(owner_med_inc_10) + owner_recent_share_10,
                       family = binomial,
                       data = datatemp)

datatemp$treatment <- propscore_model$y

# c(n = nrow(datatemp),
#   treated = sum(datatemp$treatment == 1),
#   control = sum(datatemp$treatment == 0))

# overlap removal ch6
logit_propscore <- predict(propscore_model)
res <- overlap(logit_propscore, datatemp$treatment, threshold = 0.5)

datatemp$logit_ps <- logit_propscore
datatemp$ps <- predict(propscore_model, type = "response")

# covars for mahalanobis distance and balance checks
Xmat <- datatemp[, cov_names]
Xmat$logit_ps <- logit_propscore

if (res$no.treated.lack.overlap + res$no.control.lack.overlap > 0) {
  datatemp <- datatemp[-res$index.lack.overlap, ]
  Xmat <- Xmat[-res$index.lack.overlap, ]
}

c(treated_lacking_overlap = res$no.treated.lack.overlap,
  control_lacking_overlap = res$no.control.lack.overlap,
  retained = nrow(datatemp))

rownames(datatemp) <- seq(1, nrow(datatemp), 1)
rownames(Xmat) <- seq(1, nrow(datatemp), 1)

# save prepped data so 05 rematch uses the same design
saveRDS(list(datatemp = datatemp, Xmat = Xmat),
        file.path(processed_dir, "design_data.rds"))

# summary(datatemp$ps[datatemp$treatment == 1])
# summary(datatemp$ps[datatemp$treatment == 0])


# DISTANCE MATRIX -----------------------------------------------------
# Rank-based mahalanobis on all covars with exact match in metro area
Xmatmahal <- Xmat[, cov_names]
distmat <- maha.dense(datatemp$treatment, Xmatmahal,
                      exact = datatemp$cbsa, matrix = TRUE)

# Add caliper
distmat <- add.caliper(distmat,
                       datatemp$treatment,
                       datatemp$logit_ps,
                       rg = caliper_rg,
                       stdev = TRUE,
                       penalty = caliper_penalty,
                       constant = FALSE)

# label distmat
rownames(distmat) <- rownames(datatemp)[as.numeric(rownames(distmat))]
colnames(distmat) <- rownames(datatemp)[as.numeric(colnames(distmat))]

# dim(distmat)

# prune: each treated tract keeps only 100 closest controls
for (i in 1:nrow(distmat)) {
  row <- distmat[i, ]
  finite <- row[is.finite(row)]
  if (length(finite) > n_keep) {
    cutoff <- sort(finite)[n_keep]
    row[row > cutoff] <- Inf
    distmat[i, ] <- row
  }
}

# sum(is.finite(distmat))


# MATCH: k = 2 -------------------------------------------------------
# 2 controls per treated
result_k2 <- match.os(datatemp$treatment, distmat, datatemp,
                      fine = datatemp$fine_group, ncontrol = 2)
matcheddata_k2 <- result_k2$data
# table(treatment = matcheddata_k2$treatment)

# check balance
Xmat_matched_k2 <- Xmat[as.numeric(rownames(matcheddata_k2)), ]
balance_k2 <- balance.check(Xmat, Xmat_matched_k2,
                            datatemp$treatment,
                            matcheddata_k2$treatment)
round(balance_k2, 3)[, 4:5]

# Love plot
love.plot(abs(balance_k2[, 5]),
          abs(balance_k2[, 4]),
          rownames(balance_k2))

# Fine balance: controls should = 2 x treated in every category
# table(matcheddata_k2$fine_group, matcheddata_k2$treatment)


# CHECK -------------------------------------------------------------

# Largest abs SMD after k = 2 match
max(abs(balance_k2[, 4]))


# SAVE ----------------------------------------------------------------
# covars and matched set IDs
saveRDS(matcheddata_k2, file.path(processed_dir, "matched_sets.rds"))

# balance for k = 2
saveRDS(balance_k2, file.path(processed_dir, "balance_k2.rds"))
