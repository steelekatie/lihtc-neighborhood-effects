# Do New LIHTC Developments Change Neighborhood Home Values?

Final project for STAT 5900 Observational Studies (Fall 2026).

This project asks whether new Low-Income Housing Tax Credit (LIHTC) construction changes home values and homeownership in the surrounding census tract. It compares 512 tracts with new LIHTC construction completed in 2011 - 2013 to matched control tracts in the same metropolitan area, using 2006 - 2010 and 2015 - 2019 ACS 5-year estimates.

**Main findings**
- No detectable effect on median home value (+0.4%, 95% CI -1.6% to +2.4%). Equivalence tests rule out effects larger than ±5%, overall and in lower- and higher-value neighborhoods.
- In higher-value neighborhoods, treated tracts gained about 48 more owner-occupied units than their matched controls (p = 0.0003). This result is sensitive to a moderate amount of hidden bias (Γ = 1.29).

The full paper is in [`paper/`](paper/).

## Methods

- **Treatment:** tracts with at least one LIHTC project completed in 2011 - 2013, all new construction, and no other LIHTC activity from 2000 - 2019. Controls had no LIHTC activity from 2000 - 2019.
- **Design:** optimal matching with 2 controls per treated tract, using rank-based Mahalanobis distance on 15 tract covariates, exact matching within metro area, a propensity score caliper, and fine balance on within-metro home-value quintile × renter-share tertile.
- **Inference:** average effect on the treated with 95% confidence intervals, two-sided M-statistic tests, Rosenbaum sensitivity analysis (Γ), and equivalence tests for home value.
- **Robustness:** a rematch excluding controls that border any LIHTC tract, to check for spillover between tracts.

## Repo structure

```
R/
  config.R                    shared settings (paths, design settings, outcomes, subgroups)
  functions.R                 shared functions (ATT estimate, M-test p-value)
  00_pull_data.R              pulls ACS data and 2010 tract boundaries (optional, see below)
  01_build_data.R             defines treated and control tracts, builds covariates and outcomes
  02_design.R                 propensity score, overlap, matching, balance
  03_analysis.R               estimates, tests, subgroups, sensitivity, equivalence
  04_tables_plots.R           paper tables (LaTeX) and figure
  05_rematch_no_adjacent.R    spillover check: rematch w/o bordering controls
data/raw/                     input data (see Data)
output/                       tables and figures used in the paper
fonts/                        CMU Serif, so figures match the LaTeX font
paper/                        paper source (main.tex) and PDF
```

## Data

All raw data is in `data/raw/`:

| File | Source |
|---|---|
| `LIHTCPUB.xlsx` | HUD LIHTC database (accessed October 2026) |
| `list1.xls` | Census Bureau CBSA delineation file, February 2013 |
| `acs_2010.rds`, `acs_2019.rds` | ACS 5-year tract estimates, pulled with `tidycensus` |
| `tract_geo_2010.rds` | 2010 cartographic tract boundaries, pulled with `tigris` |

Seven states (DE, GA, IL, IN, MD, NE, TX) are excluded because construction type is missing for many of their projects.

## How to run

Requires R and these packages:

```r
install.packages(c("readxl", "dplyr", "coin", "knitr", "ggplot2",
                   "showtext", "sf", "tidycensus", "tigris"))
devtools::install_github("ruoqiyu/OSTools")
```

Run the scripts in order from the `R/` folder:

```
cd R
Rscript 01_build_data.R
Rscript 02_design.R
Rscript 03_analysis.R
Rscript 04_tables_plots.R
Rscript 05_rematch_no_adjacent.R
```

`01` - `03` write intermediate files to `data/processed/`, which is rebuilt each run. `04` writes the paper's tables and figure to `output/`.

`00_pull_data.R` doesn't need to be run: its outputs are already in `data/raw/`. It's included to show how the ACS data and tract boundaries were pulled, and needs a Census API key (`tidycensus::census_api_key()`). Re-pulling the HUD database or ACS data may give slightly different numbers if the sources have been updated.
