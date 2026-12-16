# 03 LIHTC final project
# Outcomes and inference

# Reads in:
# matched_sets.rds: k = 2 matched sets from 02
# outcomes.rds: from 01

# Outputs:
# results_k2.rds: results for 04 tables/plots

# 1. inference: ATT w/ 95% CI and two-sided M-stat tests at Gamma = 1
#    for each outcome - pooled and in value subgroups (12 total)
# 2. sensitivity: Gamma where each significant result stops being significant
# 3. equivalence test for home value (+/- 5%) ADDED

# SETUP ---------------------------------------------------------------
library(dplyr)
library(coin)
library(OSTools)

# paths, outcome_names, and groups
source("config.R")
# att_estimate(), m_pval()
source("functions.R")

matcheddata <- readRDS(file.path(processed_dir, "matched_sets.rds"))
outcomes <- readRDS(file.path(processed_dir, "outcomes.rds"))


# merge outcomes back to matched data
for (v in outcome_names) {
  matcheddata[[v]] <- outcomes[[v]][match(matcheddata$GEOID, outcomes$GEOID)]
}

table(treatment = matcheddata$treatment)
# length(unique(matcheddata$mset))


#
# owner income missing for some tracts - drop for that outcome only
missing_sets <- unique(matcheddata$mset[!is.finite(matcheddata$owner_inc_change)])
matcheddata$inc_complete <- !(matcheddata$mset %in% missing_sets)

# sets missing owner income
length(missing_sets)

# which tracts
matcheddata[!is.finite(matcheddata$owner_inc_change), c("GEOID", "mset", "treatment")]

# SUBGROUPS by med home value
# subgroup of each set = its treated tract metro's home-value quintile
# lower = Q1-2, higher = Q 3-5
treated_units <- matcheddata[matcheddata$treatment == 1, ]

matcheddata$set_value_group <-
  treated_units$value_group[match(matcheddata$mset, treated_units$mset)]

matcheddata$subgroup <- groups[3]
matcheddata$subgroup[matcheddata$set_value_group %in% c(1, 2)] <- groups[2]

table(subgroup = matcheddata$subgroup[matcheddata$treatment == 1])


# INFERENCE --------------------------------------------------------
# each outcome, pooled and by subgroup
all_results <- data.frame()
for (i in 1:length(outcome_names)) {
  for (g in groups) {
    mdata <- matcheddata  # subgroup specific
    if (g != "All sets") {
      mdata <- mdata[mdata$subgroup == g, ]
    }
    if (outcome_names[i] == "owner_inc_change") {
      mdata <- mdata[mdata$inc_complete, ]
    }
    mdata$outcome <- mdata[[outcome_names[i]]]
    # ATT/CI from ch7
    est <- att_estimate(mdata)
    all_results <- rbind(all_results,
                         data.frame(outcome = outcome_names[i],
                                    subgroup = g,
                                    sets = est$sets,
                                    att = est$att,
                                    ci_low = est$att - 1.96 * est$sd_att,
                                    ci_high = est$att + 1.96 * est$sd_att,
                                    # M-test, both directions
                                    p_greater = m_pval(mdata, 1, "greater"),
                                    p_less = m_pval(mdata, 1, "less")))
  }
}

# two-sided p = 2 x smaller one-sided p
all_results$alternative <- "greater"
all_results$alternative[all_results$p_less < all_results$p_greater] <- "less"
all_results$p_min <- pmin(all_results$p_greater, all_results$p_less)
all_results$p_two <- pmin(1, 2 * all_results$p_min)

all_results[, c("outcome", "subgroup", "sets",
                "att", "ci_low", "ci_high", "p_two")]

# pooled home value as % effect
100 * (exp(unlist(all_results[1, c("att", "ci_low", "ci_high")])) - 1)

# do subgroups differ: wilcoxon rank ssum on set effects
treated_sets <- matcheddata[matcheddata$treatment == 1,
                            c("mset", "subgroup")]
diff_tests <- data.frame(outcome = outcome_names, p_difference = NA)

for (i in 1:length(outcome_names)) {
  mdata <- matcheddata
  if (outcome_names[i] == "owner_inc_change") {
    mdata <- mdata[mdata$inc_complete, ]
  }
  mdata$outcome <- mdata[[outcome_names[i]]]
  # set-level effects, label by subgroup, compare the 2 subgroups
  set_effects <- att_estimate(mdata)$set_effects
  set_effects$subgroup <-
    treated_sets$subgroup[match(set_effects$mset, treated_sets$mset)]
  set_effects$subgroup <- factor(set_effects$subgroup, levels = groups[2:3])

  res <- wilcox_test(effect ~ subgroup,
                     data = set_effects,
                     distribution = "exact",
                     alternative = "two.sided")
  diff_tests$p_difference[i] <- signif(pvalue(res), 3)
}
diff_tests

# home value by quintile, descriptive analysis
by_q <- data.frame()
for (q in 1:5) {
  # sets whose treated tract is in quintile q
  mdata <- matcheddata[matcheddata$set_value_group == q, ]
  mdata$outcome <- mdata$home_value_change
  est <- att_estimate(mdata) # back from log scale to % effect
  by_q <-
    rbind(by_q, data.frame(
      quintile = q,
      sets = est$sets,
      estimate_pct = round(100 * (exp(est$att) - 1), 2),
      ci_low_pct = round(100 * (exp(est$att - 1.96 * est$sd_att) - 1), 2),
      ci_high_pct = round(100 * (exp(est$att + 1.96 * est$sd_att) - 1), 2)))
}


by_q


# SENSITIVITY -------------------------------------------------------
# results significant at Gamma = 1 w/ two sided @ 0.05
sig_results <- all_results[all_results$p_two < 0.05, ]
rownames(sig_results) <- NULL

# Gamma where each result stops being significant
sig_results$Gamma <- NA
for (j in 1:nrow(sig_results)) {

  v <- sig_results$outcome[j]
  mdata <- matcheddata

  if (sig_results$subgroup[j] != "All sets") {
    mdata <- mdata[mdata$subgroup == sig_results$subgroup[j], ]
  }

  if (v == "owner_inc_change") {
    mdata <- mdata[mdata$inc_complete, ]
  }
  mdata$outcome <- mdata[[v]]

  # looped vs. manual checks on gamma from class
  # one-sided at 0.025; two sided 0.05
  g <- 1
  while (m_pval(mdata, g + 0.01,
                sig_results$alternative[j]) < 0.025 & g < 10) {
    g <- g + 0.01
  }
  sig_results$Gamma[j] <- g
}
sig_results[, c("outcome", "subgroup", "p_two", "Gamma")]


# 3. EQUIVALENCE (HOME VALUE) -----------------------------------------
# added after rec from Dr. Small
# I'm referencing Goeman, Solari, and Stijnen 2010 for build
# Effects between -5% and +5% count as equiv to zero
# Shift outcome by hypoth. effects

# Two one-sided tests, each at 0.05 (same as a 90% CI inside the bounds)
# H0: effect <= -5%, shifts treated outcome -log(0.95) with "greater"
# H0: effect >= +5% shifts treated outcome -log(1.05) with "less"
# equivalent if both reject
# Gamma = largest hidden bias where both still reject

equiv_pct <- 5
equiv_low <- log(1 - equiv_pct / 100)
equiv_high <- log(1 + equiv_pct / 100)

equiv_results <- data.frame()
for (g in groups) {
  mdata <- matcheddata
  if (g != "All sets") {
    mdata <- mdata[mdata$subgroup == g, ]
  }

  # effect <= -5%
  mdata_low <- mdata
  mdata_low$outcome <-
    mdata$home_value_change - equiv_low * mdata$treatment
  # effect >= +5%
  mdata_high <- mdata
  mdata_high$outcome <-
    mdata$home_value_change - equiv_high * mdata$treatment

  p_low <- m_pval(mdata_low, 1, "greater")
  p_high <- m_pval(mdata_high, 1, "less")
  p_equiv <- max(p_low, p_high)

  # both tests must reject at 0.05 to call it equivalent
  # increase gamma until either test has p > 0.05
  gamma_equiv <- NA
  if (p_equiv < 0.05) {
    gam <- 1
    while (m_pval(mdata_low, gam + 0.01, "greater") < 0.05 &
           m_pval(mdata_high, gam + 0.01, "less") < 0.05 &
           gam < 10) {
      gam <- gam + 0.01
    }
    gamma_equiv <- gam
  }

  equiv_results <- rbind(equiv_results,
                         data.frame(
                           subgroup = g,
                           sets = length(unique(mdata$mset)),
                           p_low = signif(p_low, 3),
                           p_high = signif(p_high, 3),
                           p_equiv = signif(p_equiv, 3),
                           Gamma = gamma_equiv))
}
equiv_results


# SAVE ----------------------------------------------------------------
saveRDS(list(all_results = all_results, sig_results = sig_results,
             by_q = by_q, equiv_results = equiv_results),
        file.path(processed_dir, "results_k2.rds"))
