# 04 LIHTC final project
# Tables and figures for the paper

# Reads in:
# balance_k2.rds: from 02
# results_k2.rds: from 03

# Outputs (to output/)
# table1_balance.tex, table2_results.tex, table3_equivalence.tex
# fig1_home_value_by_quintile.pdf

# Figures use CMU Serif for Overleaf
# Font files in fonts/, from cm-unicode on CTAN (Claude located)

# SETUP ---------------------------------------------------------------
library(knitr)
library(ggplot2)
library(showtext)

# paths, outcome_names, and groups
source("config.R")

balance_k2 <- readRDS(file.path(processed_dir, "balance_k2.rds"))
results_k2 <- readRDS(file.path(processed_dir, "results_k2.rds"))

all_results <- results_k2$all_results
by_q <- results_k2$by_q
equiv_results <- results_k2$equiv_results

# Claude code for font read-in:
# Computer Modern (CMU Serif) for all figures, to match the LaTeX text
font_dir <- "../fonts"
font_add("CMU Serif",
         regular = file.path(font_dir, "cmunrm.otf"),
         bold = file.path(font_dir, "cmunbx.otf"),
         italic = file.path(font_dir, "cmunti.otf"),
         bolditalic = file.path(font_dir, "cmunbi.otf"))
showtext_auto()

# Base theme for every figure
theme_paper <- theme_bw(base_family = "CMU Serif", base_size = 11) +
  theme(axis.title = element_text(face = "bold"),
        plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"))


# TABLE 1: COVARIATE BALANCE ------------------------------------------
# abs SMDs before and after matching
# fine balance groups not shown since exact
cov_labels <- c(pop_10 = "Population",
                med_hh_inc_10 = "Median household income",
                pov_rate_10 = "Poverty rate",
                pct_nh_white_10 = "Share non-Hispanic white",
                pct_nh_black_10 = "Share non-Hispanic Black",
                pct_hispanic_10 = "Share Hispanic",
                pct_renter_10 = "Share renter-occupied",
                vacancy_rate_10 = "Vacancy rate",
                pct_pre1950_10 = "Share built before 1950",
                pct_post2000_10 = "Share built 2000 or later",
                pct_ba_plus_10 = "Share with bachelor's degree or more",
                med_home_value_10 = "Median home value",
                owner_units_10 = "Owner-occupied units",
                owner_med_inc_10 = "Owners' median income",
                owner_recent_share_10 = "Share of owners who moved in recently",
                logit_ps = "Propensity score (logit)")

# balance.check() columns
balance_table <- data.frame(Variable = cov_labels[rownames(balance_k2)],
                            Before = round(balance_k2[, 5], 3),
                            After = round(balance_k2[, 4], 3))
rownames(balance_table) <- NULL
balance_table

# latex output for overleaf
tex <-
  kable(balance_table, format = "latex", booktabs = TRUE, linesep = "",
        col.names = c("Variable", "Before matching", "After matching"),
        caption = paste("Standardized mean differences, treated vs. control tracts, 2010 ACS values",
                        "Home-value quintile and renter-share tertile are finely balanced (not shown)."),
        label = "balance")
writeLines(tex, file.path(out_dir, "table1_balance.tex"))


# LOVE PLOT (not in paper) --------------------------------------------
# CLAUDE plot --
love_data <- data.frame()
for (r in 1:nrow(balance_table)) {
  love_data <-
    rbind(love_data,
          data.frame(
            Variable = balance_table$Variable[r],
            Matching = c("Before matching", "After matching"),
            SMD = abs(c(balance_table$Before[r], balance_table$After[r]))))
}

love_data$Variable <-
  factor(love_data$Variable,
         levels = balance_table$Variable[order(abs(balance_table$Before))])

love_data$Matching <- factor(love_data$Matching,
                             levels = c("Before matching", "After matching"))

love_plot <- ggplot(love_data, aes(x = SMD,
                                   y = Variable,
                                   color = Matching)) +
  geom_vline(xintercept = 0.1, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("gray70", "black")) +
  labs(x = "Absolute standardized mean difference", y = NULL, color = NULL) +
  theme_paper +
  theme(legend.position = "bottom",
        axis.title.x = element_text(face = "bold", margin = margin(t = 12)))
love_plot


# TABLE 2: MAIN RESULTS -----------------------------------------------

short_outcome <- c("Median home value (%)", # logged
                   "Owner-occupied units", # count
                   "Owners' median income (%)", # logged
                   "Recent owner movers (pp)") # pp shift

# build table by row
# 4 outcomes x 3 groups = 12 rows
# each outcome's rows All, Lower, Higher subgroups
results_table <- data.frame()
for (i in 1:length(outcome_names)) {
  for (g in groups) {
    # row in all_results from 03_ for this outcome and group
    r <- which(all_results$outcome ==
                 outcome_names[i] & all_results$subgroup == g)

    # estimate and 95% CI
    est <- all_results$att[r]
    lo <- all_results$ci_low[r]
    hi <- all_results$ci_high[r]

    if (i %in% c(1, 3)) { # logs - convert
      est <- 100 * (exp(est) - 1)
      lo <- 100 * (exp(lo) - 1)
      hi <- 100 * (exp(hi) - 1)
      digits <- 1
    } else if (i == 4) { # pp - conveert
      est <- 100 * est
      lo <- 100 * lo
      hi <- 100 * hi
      digits <- 1
    } else {
      digits <- 0
    }

    # outcome name only on its first row
    outcome_cell <- ""
    group_cell <- g
    if (g == "All sets") {
      outcome_cell <- short_outcome[i] # outcome name
      group_cell <- "All"
    }

    # bind to build
    results_table <- rbind(results_table, data.frame(
      Outcome = outcome_cell,
      Group = group_cell,
      Sets = all_results$sets[r],
      Estimate = formatC(est, format = "f", digits = digits),
      CI = paste0("(", formatC(lo, format = "f", digits = digits), ", ",
                  formatC(hi, format = "f", digits = digits), ")"),
      p = format(signif(all_results$p_two[r], 2), scientific = FALSE)))
  }
}
results_table

tex <- kable(results_table, format = "latex", booktabs = TRUE,
             linesep = c("", "", "\\addlinespace"), # blank line after ev outcome
             col.names = c("Outcome", "Neighborhoods", "Sets",
                           "Estimate", "95% CI", "p"),
             caption = "Effect of new LIHTC development on treated tracts, 2010 to 2019",
             label = "results")
writeLines(tex, file.path(out_dir, "table2_results.tex"))


# TABLE 3: EQUIVALENCE (HOME VALUE) -----------------------------------
# p = larger of the 2 one-sided p-values
# Gamma = largest hidden bias where both one-sided tests still reject
equiv_table <- data.frame(Group = equiv_results$subgroup,
                          Sets = equiv_results$sets,
                          p = NA,
                          Gamma = NA)
for (r in 1:nrow(equiv_results)) {
  if (equiv_results$p_equiv[r] < 0.0001) {
    equiv_table$p[r] <- "$<$ 0.0001"
  } else {
    equiv_table$p[r] <- format(signif(equiv_results$p_equiv[r], 2), scientific = FALSE)
  }
  equiv_table$Gamma[r] <- formatC(equiv_results$Gamma[r], format = "f", digits = 2)
}
equiv_table$Group[equiv_table$Group == "All sets"] <- "All"
equiv_table

tex <- kable(equiv_table, format = "latex", booktabs = TRUE,
             escape = FALSE, linesep = "",
             col.names = c("Neighborhoods", "Sets",
                           "$p$ (equivalence)", "$\\Gamma$"),
             caption = "Equivalence tests for the effect on median home value, with bounds of $\\pm$5\\%",
             label = "equivalence")
writeLines(tex, file.path(out_dir, "table3_equivalence.tex"))


# FIGURE 1: HOME VALUE BY QUINTILE ------------------------------------
# estimates and 95% CIs by treated tract's within-metro home-value quintile
# orange = lower-value (Q1-2)
# blue = higher-value (Q3-5)
by_q$label <- paste0("Q", by_q$quintile, "\n(", by_q$sets, " sets)")
by_q$subgroup <- groups[3]
by_q$subgroup[by_q$quintile %in% c(1, 2)] <- groups[2]
by_q$subgroup <- factor(by_q$subgroup, levels = groups[2:3])

quintile_plot <- ggplot(by_q, aes(x = label, y = estimate_pct, color = subgroup)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = ci_low_pct, ymax = ci_high_pct), width = 0.15) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("#D2601A", "#2B6CB0"), name = NULL) +
  labs(x = "Within-metro home-value quintile of the treated tract, 2010 ACS values",
       y = "Effect on median home value (%)") +
  theme_paper +
  # extra room under x axis
  theme(legend.position = "bottom",
        axis.title.x = element_text(face = "bold", margin = margin(t = 12)),
        plot.margin = margin(t = 5.5, r = 5.5, b = 15, l = 5.5))

ggsave(file.path(out_dir, "fig1_home_value_by_quintile.pdf"), quintile_plot, width = 6.5, height = 4.5)


