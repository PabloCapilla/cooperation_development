# Cooperative alloparental care and offspring development analyses

This repository contains the curated data, R scripts, model outputs, tables, and figures used for the analyses in the scientific manuscript:

**Manuscript title:** Cooperative alloparental care slows offspring telomere attrition and buffers growth against variable rainfall in a wild Kalahari bird

**Authors:** Pablo Capilla-Lasheras, Emma M. Wood, Antony M. Brown, Andrew J. Young

## Repository contents

```text
data/      Curated CSV files used by the analysis scripts
scripts/   R scripts for provisioning, growth, telomere, and figure analyses
tables/    HTML tables generated from fitted models
plots/     Figure panels, saved ggplot objects, and manuscript figures
README.Rmd This file
```

## Analysis overview

The analyses are organised into three main result sections.

## 1. Provisioning behaviour

Scripts:

- `scripts/01a_provisioning_analyses_total_prov_rate.R`
- `scripts/01b_provisioning_analyses_prey_item.R`

Input data:

- `data/01a_total_prov.csv`
- `data/01b_complete_prey_type.csv`

These scripts analyse how developmental rainfall and helper number relate to total provisioning rate and the proportion of large prey items delivered during the nestling period. Models are fitted with `lme4`, using Poisson or binomial mixed-effects models as appropriate.

Main outputs:

- `tables/Table_1.html`
- `tables/Table_2.html`
- `tables/Table_3.html`
- `plots/Fig_1a.RDS`
- `plots/Fig_1b.RDS`

## 2. Growth

Scripts:

- `scripts/02a_analysis_growth_d7_9.R`
- `scripts/02b_analysis_growth_d3045.R`

Input data:

- `data/02a_mass_data79.csv`
- `data/02b_mass_data30.csv`

These scripts analyse offspring mass during the nestling period and post-fledging body size traits, including mass, tarsus length, and wing length. Models test associations with developmental rainfall, helper number, age, brood size, sex, and, where available, egg volume.

Main outputs:

- `tables/Table_4.html`
- `tables/Table_5.html`
- `tables/Table_S1.html`
- `tables/Table_S2.html`
- `tables/Table_S3.html`
- `plots/Figure_2.png`

## 3. Telomere dynamics

Scripts:

- `scripts/03a_analysis_telomere.R`
- `scripts/03b_analysis_telomere_hatchlings.R`
- `scripts/03c_analysis_telomere_fledglings.R`
- `scripts/03d_analysis_telomere_d13.R`

Input data:

- `data/03a_telomere_data_repeated.csv`
- `data/03b_telomere_data_hatchlings.csv`
- `data/03c_telomere_data_fledglings.csv`

These scripts analyse relative telomere length across development, including repeated measurements, and age-restricted complementary analyses. Models include developmental rainfall, helper number, age, sample storage duration, brood size, sex, and random effects for plate, season, clutch, group, individual, and mother where relevant.

Main outputs:

- `tables/Table_6.html`
- `tables/Table_6_4d.html`
- `tables/Table_7.html`
- `tables/Table_8.html`
- `tables/Table_S4.html`
- `plots/Figure_3.png`
- `plots/plot_d5_d13.png`
- `plots/plot_d13_d30.png`

## Figure assembly

Script:

- `scripts/Figure_1.R`

Input files:

- `plots/Fig_1a.RDS`
- `plots/Fig_1b.RDS`

Output:

- `plots/Figure_1.png`

## Software requirements

The analyses are written in R. The scripts use the following R packages:

- `cowplot`
- `DHARMa`
- `dplyr`
- `ggplot2`
- `gt`
- `lme4`
- `lubridate`
- `marginaleffects`
- `partR2`
- `performance`
- `usefulR`

Install missing packages before running the scripts:

```{r install-packages, eval=FALSE}
install.packages(c(
  "cowplot",
  "DHARMa",
  "dplyr",
  "ggplot2",
  "gt",
  "lme4",
  "lubridate",
  "marginaleffects",
  "partR2",
  "performance"
))
```

`usefulR` is used for helper functions such as `table_results()`. It is available from its GitHub repository.

## Reproducing the analyses

Run scripts from the repository root so that relative paths such as `./data/...`, `./tables/...`, and `./plots/...` resolve correctly.

Recommended run order:

```{r run-analyses, eval=FALSE}
source("scripts/01a_provisioning_analyses_total_prov_rate.R")
source("scripts/01b_provisioning_analyses_prey_item.R")
source("scripts/Figure_1.R")

source("scripts/02a_analysis_growth_d7_9.R")
source("scripts/02b_analysis_growth_d3045.R")

source("scripts/03a_analysis_telomere.R")
source("scripts/03b_analysis_telomere_hatchlings.R")
source("scripts/03c_analysis_telomere_fledglings.R")
source("scripts/03d_analysis_telomere_d13.R")
```

The scripts save generated tables to `tables/` and figure files to `plots/`. Some scripts also print model summaries, likelihood-ratio tests, residual checks, and variance summaries to the R console.

## Data

The `data/` directory contains curated CSV files used directly by the analysis scripts. Variables include provisioning counts and session duration, rainfall, helper number, offspring mass and morphology, relative telomere length, sample storage duration, age, brood size, sex, clutch identity, group identity, season, individual identity, and maternal identity.

## Outputs

Generated outputs are already present in the repository:

- HTML model tables in `tables/`
- Manuscript figures and supporting plot files in `plots/`

Re-running the scripts may overwrite existing outputs with newly generated versions.

## Citation

If using this repository, please cite the associated manuscript:

Capilla-Lasheras, P.^, Wood, E. M.^, Brown, A. M., & Young, A. J. *Cooperative alloparental care slows offspring telomere attrition and buffers growth against variable rainfall in a wild Kalahari bird*. ^ Equally contributing authors. Manuscript in preparation / under review.
