# A meta-analysis of the differential effect of generative AI on performance in knowledge work

This repository contains the data, code and figures for a meta-analysis of AI x skill interaction effects on worker performance. It is work in progress (TUM School of Management, Chair for Strategy and Organization, with LMU Munich); the manuscript is in preparation. Results are reported in the manuscript, not here.

## Overview

Each included study reports an interaction between AI access (or exposure) and a measure of prior skill or experience. Every interaction is converted to a partial correlation (Aloe & Thompson, 2013) and pooled on Fisher's z scale (van Aert, 2023). A positive value means AI benefits the lower-skill group more (the skill gap narrows), a negative value means AI benefits the higher-skill group more (the gap widens).

The analysis consists of a three-level random-effects meta-analysis (effect sizes nested in studies) with cluster-robust standard errors, sensitivity analyses (degrees-of-freedom rule, leave-one-study-out, influence diagnostics, largest studies excluded, two-level check), publication-bias tests (funnel plot, multilevel Egger test, rank test), moderator analyses and small-sample bias checks for partial correlations (UWLS+3, RE_ss).

## Repository Structure

```
Code/
  rscript.R             full analysis: effect-size conversion, main model,
                        sensitivity analyses, forest plot, publication bias,
                        moderators, small-sample bias checks
  rob_traffic_light.R   risk-of-bias traffic-light plots (RoB 2 and ROBINS-I)
Data/
  magenai_coding_sheet.csv   coding sheet, one row per effect size, statistics
                             as printed in the primary studies (no conversions)
  bias_results.csv           risk-of-bias ratings, one row per coded effect
                             (RoB 2 or ROBINS-I domains, semicolon-separated)
Plots/
  figure_forest_main.pdf / .png          forest plot with model weights
  figure_funnel.pdf / .png               funnel plot (Fisher's z)
  figure2_moderator_short.pdf / .png     main moderator figure
  figure2_moderator_overview.pdf / .png  all moderators (supplement)
  figure_forest_main_data.csv            data behind the forest plot
  figure_funnel_data.csv                 data behind the funnel plot
  figure2_moderator_short_data.csv       data behind the main moderator figure
  figure2_moderator_overview_data.csv    data behind the moderator overview
  forest_split_by_skill_measure.pdf / .png  forest plot split by skill measure (preregistered)
  figure_rob_traffic_light_rob2.png      risk-of-bias traffic lights, RoB 2 studies
  figure_rob_traffic_light_robins.png    risk-of-bias traffic lights, ROBINS-I studies
  table1_descriptives.csv                study and effect counts per moderator level
  table_robustness.csv                   main model and sensitivity analyses
  table_rob_counts.csv                   risk-of-bias judgements per tool
  table_rob_subgroups.csv                pooled effect by risk-of-bias level
  table_heterogeneity.csv                multilevel I2 (total, between, within
                                         study), variance components and 95%
                                         prediction interval, main model
  table_publication_bias.csv             multilevel Egger test (CR2) and rank
                                         correlation test
  table_uwls_weights.csv                 UWLS+3 weight share per effect, largest first
  table_task_groups_prior_performance.csv  task groups within the effects that measure
                                         skill as prior performance (exploratory)
Prisma/
  prisma_flow.png/.pdf  PRISMA 2020 flow diagram
```

## 1. System Requirements

Last run with R 4.6.0 on macOS 15.7 (earlier runs: R 4.3.3 on macOS and Linux). No special hardware is needed; a full run takes about a minute. The repository needs less than 25 MB of storage. No random numbers are used.

| Package | Version of the last run |
|---|---|
| tidyverse | 2.0.0 (dplyr 1.2.1, purrr 1.2.2, readr 2.2.0, stringr 1.6.0, ggplot2 4.0.3) |
| readxl | 1.5.0 |
| metafor | 5.0.1 |
| clubSandwich | 0.7.0 |

## 2. Installation Guide

1. Install R (https://cran.r-project.org) and, optionally, RStudio.
2. Install the packages once:

```r
install.packages(c("tidyverse", "readxl", "metafor", "clubSandwich"))
```

Installation takes a few minutes on a normal laptop.

## 3. Data

`Data/magenai_coding_sheet.csv` is the coding sheet, one row per effect size. It holds the statistics as printed in the primary studies (coefficients, standard errors, t, F, p, cell means / SDs / n), the study descriptors used as moderators, and the page where each number was taken from. Six effect sizes are not printed in a paper and were recalculated from participant-level data (see Data availability below). The column info_taken states the source of every row. Rows with `Include = y` enter the analysis. All conversions to a common effect size happen in `Code/rscript.R`:

- Every row is first turned into a t value. Priority: printed t (or signed root of a printed F) > coefficient / SE (SE from a 95% CI as width / 3.92) > contrast of two subgroup effects > printed p-value.
- Then r = t / sqrt(t^2 + df), Fisher z = atanh(r), sampling variance 1 / (df - 1).
- df: `df_manual` if filled, else `n_clusters - 1`, else `n_observations - p_total - 1`.
- Sign: positive always means AI helps the lower-skill group more.

The two sensitivity sets are coded in the sheet as well: `exposure_effect` = y marks effects whose treatment is group-level exposure to AI rather than individual access (removed in the "without exposure effects" model and shown as the moderator "AI access vs exposure"), and `largest_study` = y marks the largest observational studies (removed in the "without largest studies" model). Preregistered moderators are study design, performance metric, skill measure (prior performance vs experience), extraction route, publication status and risk of bias (table_rob_subgroups.csv). The seventh preregistered moderator, task structure (execution vs judgment), was replaced by the three-level task type, which is exploratory. All other moderators (setting, domain, skill operationalisation, AI access vs exposure, AI comparison, three-level task type, task level, publication year, model release year) are exploratory: they were defined after the preregistered analyses, the figure data tables mark them in the exploratory column, and the captions say so. Pooled estimates (main model and sensitivity analyses) use CR2 standard errors with Satterthwaite degrees of freedom; subgroup estimates in the moderator figures use the model-based interval of the three-level model. The column `interval_type` in the figure data states which applies to each row.

`Data/bias_results.csv` holds the risk-of-bias ratings, one row per coded effect (`report_id` matches `effect_id`), with the RoB 2 domains for randomised and within-subject studies and the ROBINS-I domains for non-randomised studies. Both scripts read it.

### Data availability

- [x] The authors have legitimate access to and permission to use all data used in this study.
- [x] The authors have permission to redistribute the data contained in this repository.
- [ ] All data are publicly available.
- [x] Some data cannot be made publicly available.

Both data files were coded by the authors from the 32 included studies, which are cited in the Supplementary Materials (Table S3 and References). For two studies, the authors shared participant-level data on request: Freeman et al. (2024; Freeman_01 to Freeman_04) and Brott (2026; Brott_01). These raw data are not part of this repository and are not shared publicly; requests should go to the original authors. The repository contains only the statistics we calculated from them. Mohamed_01 was recalculated from the study's own public replication package. Moderators are defined in Supplementary Table S2.

## 4. Instructions for Use

The script reads `../Data/magenai_coding_sheet.csv`, so it must be run from the `Code` folder.

From the terminal:

```bash
cd Code
Rscript rscript.R
```

In RStudio: open `Code/rscript.R`, choose Session > Set Working Directory > To Source File Location, then run the whole script.

All results are printed to the console; the figures and tables listed under Repository Structure are written to `Plots/`. Small differences in the third decimal can come from other package versions.

For the risk-of-bias traffic-light plots, run `Rscript rob_traffic_light.R` from the `Code` folder; it reads `Data/bias_results.csv` and writes to `Plots/`.

## 5. Figures and Tables in the Paper

The code produces all estimates and all result figures and tables. Not produced by the code: Fig. 1 (schematic), Fig. S1 (PRISMA flow diagram, in `Prisma/`) and Tables S1 to S3 (search strings, moderator definitions, study overview).

| Paper | Script | Output in `Plots/` |
|---|---|---|
| Fig. 2 | `rscript.R` | `figure2_moderator_short` (.pdf, .png, _data.csv) |
| Fig. S2 | `rob_traffic_light.R` | `figure_rob_traffic_light_robins.png` |
| Fig. S3 | `rob_traffic_light.R` | `figure_rob_traffic_light_rob2.png` |
| Fig. S4 | `rscript.R` | `forest_split_by_skill_measure` (.pdf, .png) |
| Fig. S5 | `rscript.R` | `figure_funnel` (.pdf, .png, _data.csv) |
| Table S4 | `rscript.R` | `table_robustness.csv` |
| Table S5 | `rscript.R` | `table_rob_subgroups.csv` |
| Numbers in the text | `rscript.R` | `table_heterogeneity.csv`, `table_publication_bias.csv`, `table_uwls_weights.csv`, `figure2_moderator_overview_data.csv`, `table_task_groups_prior_performance.csv` |

## 6. License

Code: MIT License. Data and figures: CC BY 4.0. See `LICENSE.txt`. If you use this material, please cite the manuscript (reference to follow once available).

## 7. References

Aloe, A. M., & Thompson, C. G. (2013). The synthesis of partial effect sizes. Journal of the Society for Social Work and Research, 4(4), 390–405.

Sterne, J. A. C., et al. (2016). ROBINS-I: a tool for assessing risk of bias in non-randomised studies of interventions. BMJ, 355, i4919.

Sterne, J. A. C., et al. (2019). RoB 2: a revised tool for assessing risk of bias in randomised trials. BMJ, 366, l4898.

van Aert, R. C. M. (2023). Meta-analyzing partial correlation coefficients using Fisher's z transformation. Research Synthesis Methods, 14, 768–773.

The 32 included studies (the sources of the coding sheet) are cited in the Supplementary Materials.
