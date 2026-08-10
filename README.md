# Cooperative alloparental care slows offspring telomere attrition and buffers growth against variable rainfall in a wild Kalahari bird

This repository contains data, R scripts, model outputs, tables, and figures associated with the analyses and results presented in:

Pablo Capilla-Lasheras^, Emma M. Wood^, Antony M. Brown, Andrew J. Young. in press. *Cooperative alloparental care slows offspring telomere attrition and buffers growth against variable rainfall in a wild Kalahari bird*. Philosophical Transactions of the Royal Society B. DOI: 10.1098/rstb.2025.0325

^ Equally contributing authors

## Repository contents

```text
data/      Data CSV files used by the analysis scripts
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

`usefulR` is used for helper functions such as `table_results()`. It is available from its [GitHub repository](https://github.com/BEAW-Lab/usefulR).

## Reproducing the analyses

Run scripts from the repository root so that relative paths such as `./data/...`, `./tables/...`, and `./plots/...` resolve correctly. The scripts save generated tables to `tables/` and figure files to `plots/`. Some scripts also print model summaries, likelihood-ratio tests, residual checks, etc, to the R console.