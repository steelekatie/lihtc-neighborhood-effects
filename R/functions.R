# LIHTC final project
# Shared functions for 03 and 05, sourced at the top of each
# m_pval() needs library(OSTools) loaded first

# ATT, SD, and set-level effects
# code from ch7
att_estimate <- function(mdata) {
  # re-make factor so table() only counts matches in input subset
  mdata$mset <- factor(as.character(mdata$mset))
  stratumsize <- table(mdata$mset)
  mset01 <- table(mdata$treatment, mdata$mset)
  no_matched_sets <- length(stratumsize)
  unique_matched_set <- names(stratumsize)
  # n treated / n controls per set (1/2)
  nts <- mset01[2,]
  ncs <- mset01[1,]

  # weights for ATT
  weights_att <- nts

  matched_set_treatment_effect <- rep(0, no_matched_sets)

  for (s in 1:no_matched_sets) {
    treated_units <-
      which(mdata$mset == unique_matched_set[s] & mdata$treatment == 1)

    control_units <-
      which(mdata$mset == unique_matched_set[s] & mdata$treatment == 0)

    matched_set_treatment_effect[s] <-
      mean(mdata$outcome[treated_units]) - mean(mdata$outcome[control_units])
  }
  att <- sum(weights_att * matched_set_treatment_effect) / sum(weights_att)

  # noise variance controls spread in each set
  tempmodel <- lm(outcome ~ mset + mset * treatment, data = mdata)
  sigma_eps_sq <- deviance(tempmodel) / df.residual(tempmodel)

  # SD of ATT
  sd_att <- sqrt(sum(weights_att^2 * sigma_eps_sq *
                       (1 / nts + 1 / ncs)) / sum(weights_att)^2)

  list(att = att,
       sd_att = sd_att,
       sets = no_matched_sets,
       set_effects = data.frame(mset = unique_matched_set,
                                effect = matched_set_treatment_effect))
}

# one-sided M-stat p-value at input Gamma
m_pval <- function(mdata, Gamma, alternative) {
  sens.analysis.full(mdata$outcome,
                     mdata$treatment,
                     as.integer(factor(mdata$mset)),
                     Gamma = Gamma,
                     method = "m",
                     alternative = alternative)$pval
}
