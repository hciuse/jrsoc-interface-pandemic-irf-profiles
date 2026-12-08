# `jrsoc-interface-pandemic-irf-profiles` — Comprehensive Replication Guide

**Analysis code** for a study on how social influence shapes protective behavior intentions in a hypothetical pandemic, using **PLS-SEM** and **Influence-Response Function (IRF) analysis**. The survey (Germany, October–November 2024) asked about intentions in a scenario of a new pandemic caused by a fictional influenza variant; COVID-19 appears only in attitude items asked before the scenario. Submitted to *Journal of the Royal Society Interface*.

---

## Table of Contents

1. Study Overview
2. Repository Structure
3. Prerequisites & Installation
4. Data Requirements
5. Pipeline Overview
6. Generating All Figures
7. Figure and Table Replication
8. Report Generation
9. Troubleshooting

---

## 1. Study Overview

The study investigates how **social influence** — from household members, friends, coworkers, and the general public — shapes willingness to engage in protective behaviors (mask-wearing, distancing, vaccination). Participants in Germany (survey October–November 2024) reported their intentions in a hypothetical scenario, a new pandemic caused by a fictional influenza variant: first at baseline, then assuming that a given social group adheres less or more. COVID-19 appears only in attitude items asked before the scenario.

Key methodological components:
- **PLS-SEM** (Partial Least Squares Structural Equation Modeling) via the `seminr` package
- **Influence-Response Function (IRF) analysis** — classifying participants into 5 influence-response profiles based on how their reported behavior intentions change across three levels of perceived social influence (low, mid, high)
- **Sensitivity-based classification** — participants are classified at sensitivity levels 0–10 based on the threshold at which their IRF pattern no longer qualifies as "flat"

### The 5 IRF Groups

| Group | Label | Interpretation |
|-------|-------|----------------|
| `pos-inf` | Conformers | Behavior increases with perceived social influence |
| `no-inf` | Individualists | Behavior does not vary with social influence |
| `neg-inf` | Rationalists | Behavior decreases as perceived social influence increases |
| `pos-neg` | Overprotectors | Behavior increases then decreases with influence |
| `neg-pos` | Risk-Takers | Behavior decreases then increases with influence |

### The 12 Measurement Contexts

Each participant is classified in **12 separate contexts** — all combinations of:

- **4 Social Contexts**: Household, Friends, Coworkers, Country (the `Work` prefix in data column names refers to this Coworkers context)
- **3 Protective Behaviors**: Mask, Distancing, Vaccination

---

## 2. Repository Structure

All tracked files:

```
jrsoc-interface-pandemic-irf-profiles/
├── _targets.R               # Pipeline definition (targets package)
├── _dependencies.R          # Declares quarto for renv's dependency scan; never sourced
├── run_targets.R            # Entry point: sources _targets.R and runs tar_make()
├── .Rprofile                # Activates renv when R starts in the project
├── .gitignore
├── LICENSE
├── README.md
├── renv.lock                # Locked package versions (R 4.6.2)
├── jrsoc-interface-pandemic-irf-profiles.Rproj  # RStudio project file
│
├── R/                       # Functions, sourced by the pipeline via tar_source()
│   ├── 00_data_wrangling.R        # Merges and cleans the raw survey exports; used only if the raw export is present
│   ├── 01_analysis.R              # Descriptive statistics and figures, quota comparisons, trust and risk scores, IRF data, model selection and plots, control-variable comparison
│   ├── 02_export.R                # Classifies every participant in the 12 contexts at sensitivity levels 0–10 → cleaned_data/classified.csv
│   ├── 03_export_normalized.R     # The same on the normalized 0–50–100 scale → cleaned_data/classified_normalized.csv
│   ├── 04_export_abm_profiles.R   # Mean normalized IRF per group, exported as input for an agent-based model
│   ├── 05_sem_figure_table.R      # Figure 2 (construct-level paths of the combined PLS-SEM model) and Table 4 (indicator weights)
│   ├── 06_sem_betas_text_values.R # Table 3 (path coefficients and R² of the four models) and the SEM values printed in the text
│   ├── 07_sensitivity_figure.R    # Figure 9 (group shares across sensitivity levels 0–10)
│   ├── 08_supp_irf_controls.R     # Table 5 (ΔAIC of the control variables in the normalized IRF models)
│   ├── 09_profile_stability.R     # Profile change within persons → tables/profile_stability.csv
│   ├── create_model.R             # Core PLS-SEM model (measurement and structural model)
│   ├── create_model_costs.R       # Robustness model: one-time and recurring costs as separate constructs
│   ├── create_model_media_attitude.R  # Robustness model: media frequency → attitude
│   ├── create_model_media_risk.R      # Robustness model: media frequency → risk perception
│   ├── create_model_media_trust.R     # Robustness model: media frequency → trust in institutions
│   ├── irf_pattern_classes.R      # Figure 1 (schematic of the nine IRF pattern classes)
│   ├── other_functions.R          # bootstrap_with_gc(): seminr bootstrap with garbage collection
│   ├── profile_colours.R          # One colour per response profile (those of Figure 1), for Figure 9 and reports 06 and 08
│   └── variants.R                 # Parameter tables for the 8 SEM reports and the 12 context reports
│
├── reports/                 # Quarto report sources (rendered HTML is gitignored)
│   ├── 01_descr_stats.qmd                    # Sample description and quota comparison
│   ├── 02_sem_analysis.qmd                   # PLS-SEM results, one report per model variant (8)
│   ├── 03_correlation_analysis.qmd           # Correlation analysis
│   ├── 04_irf_analysis.qmd                   # IRF overview; writes Figure 3
│   ├── 05_context_analysis.qmd               # IRF analysis per context (12 reports)
│   ├── 06_midpoint_analysis.qmd              # Midpoint analysis; writes Figure 10
│   ├── 07_train_group_classifier_report.qmd  # Group classifier (not used in the manuscript)
│   └── 08_group_comparison.qmd               # Group comparison; writes Tables 1, 2 and 6 and Figures 11 and 12
│
├── classifier/              # Not used in the manuscript; kept for reference
│   └── 04_train_group_classifier.R  # Group classifier training
│
├── tables/
│   └── sem_indicator_labels.csv  # English indicator labels (input for Table 4 and Figure 7)
│
├── data/                    # Only a placeholder file; put the quota files from OSF here — see Section 4
├── cleaned_data/            # Only a placeholder file; put the cleaned and classified data from OSF here — see Section 4
└── renv/                    # renv activation script and settings (activate.R, settings.json, .gitignore)
```

The pipeline creates `_targets/` (its store), `plots/`, the other files in `tables/` and the rendered reports; none of them is tracked.

---

## 3. Prerequisites & Installation

### Software Requirements

- **R 4.6.2** (the version recorded in renv.lock)
- **RStudio** (recommended) or any R-capable editor
- **Quarto** (for rendering `.qmd` reports) — download from https://quarto.org

### R Package Dependencies

The pipeline manages dependencies via renv. After cloning the repository:

```r
# Open the project in RStudio (jrsoc-interface-pandemic-irf-profiles.Rproj)
# Then run:

renv::restore()
```

This will install all packages at the versions locked in renv.lock.

**Core packages used** (versions as in renv.lock):
| Package | Purpose |
|---------|---------|
| `targets` 1.12.0 | Reproducible pipeline |
| `seminr` 2.5.0 | PLS-SEM estimation |
| `tidyverse` 2.0.0 | Data manipulation |
| `lme4` | Mixed-effects models of the IRFs |
| `ggplot2` | Plotting |
| `viridis` | Colorblind-friendly palettes |
| `ggbeeswarm` |beeswarm scatter overlays |
| `ggsignif` | Significance annotations |
| `kableExtra` | Table formatting |
| `quarto` / `rmarkdown` | Report rendering |
| `caret`, `nnet`, `randomForest`, `xgboost` | Group classifier (optional, only for `report_classifier`) |

### System Requirements

- **Windows, macOS, or Linux**
- Minimum 8 GB RAM (bootstrap runs with 5000 iterations are memory-intensive)
- ~2 GB disk space for pipeline artifacts

---

## 4. Data Requirements

> ⚠️ **No data is included in this repository.** Both `data/` and `cleaned_data/` ship only with placeholder instruction files. The required data files must be downloaded from the companion **OSF repository** and placed into these folders manually before running the pipeline.

### Files to Download From OSF

Place the following files into the indicated folders:

```
data/
├── agexgender_quotas.csv       # Age × gender target quotas
└── state_quotas.csv            # State target quotas

cleaned_data/
├── fixed_other_complete_data.rds   # Cleaned, attention-checked survey data
├── classified.csv                  # IRF classifications (all sensitivity levels 0–10, 12 contexts)
└── classified_normalized.csv       # IRF classifications, normalized 0–50–100 scale
```

Once these files are in place, [_targets.R:70](_targets.R#L70) reads `cleaned_data/fixed_other_complete_data.rds` directly and the pipeline runs all downstream targets normally. The upstream cleaning code (merging the two Limesurvey exports, filtering on attention checks and completeness, masking invalid context items, and recoding free-text fields) lives in [R/00_data_wrangling.R](R/00_data_wrangling.R) and is retained for transparency, but is not part of the reproducible pipeline.

---

## 5. Pipeline Overview

The pipeline is defined in _targets.R and orchestrates all analysis steps using the `targets` package.

### Pipeline Stages (in execution order)

```
1. Data Preparation
   ├── merge_datasets()           → merged_data
   ├── extract_job_other()        → job_other (saved to data/job_other.csv)
   ├── extract_timing()           → timing_data
   ├── get_complete_data()        → raw_complete_data
   ├── fix_other()                → fixed_other_complete_data
   └── save_data()                → saved CSV/RDS files
   (not executed in the OSF-reproducible path — see Section 4; pipeline loads fixed_other_complete_data.rds directly)

2. Descriptive Statistics
   ├── generate_descr_stats()    → descr_stats
   ├── plot_descriptives()        → descriptive_plots
   ├── compare_agexgender_quotas() → agexgender_quota
   ├── visualize_agexgender_quota_comparison() → agexgender_quota_plots
   ├── compare_state_quotas()     → state_quota
   ├── visualize_state_quota_comparison() → state_quota_plots
   ├── plot_education_data()      → education_plot
   ├── plot_media_data()          → media_plots
   ├── plot_trust_institutions()  → trust_plot
   └── plot_c19()                → c19_plot

3. SEM Model Estimation
   ├── prepare_sem_data()         → sem_data
   ├── seminr::mean_replacement() → sem_data_imputed (missing values replaced once, on the full sample)
   ├── create_model() × 4         → model_aggregated, model_mask, model_distancing, model_vaccination
   ├── estimate_pls() × 4         → est_aggregated, est_mask, est_distancing, est_vaccination
   └── summary() × 4             → sum_aggregated, etc.

4. Bootstrap Validation (if bootstrap_enabled = TRUE)
   ├── bootstrap_with_gc() × 4 + first-stage × 4 → bst_*, bst_fs_*
   ├── summary() × 8             → sum_bst_*, sum_bst_fs_*
   ├── write_sem_path_figure()    → fig2_sem_paths_files (Figure 2)
   ├── write_sem_betas_table()    → sem_betas_table_file (Table 3)
   ├── write_sem_indicator_table() → sem_indicator_table_files (Table 4)
   └── write_sem_text_values()    → sem_text_values_file (SEM values in the text)

5. Additional Models (robustness)
   ├── create_model_costs()       → model_costs (one-time vs. repeated costs)
   ├── create_model_media_attitude() → model_media_attitude
   ├── create_model_media_trust()  → model_media_trust
   ├── create_model_media_risk()  → model_media_risk
   └── estimate_pls() for each; bootstraps only if bootstrap_enabled and bootstrap_extra_enabled are both TRUE

6. IRF Analysis
   ├── add_trust_scores()         → data_with_trust_scores
   ├── add_c19_risk()             → data_with_trust_scores_and_c19_risk
   ├── improve_irf_models()      → find_best_control
   ├── improve_normalized_irf_models() → find_best_control_normalized
   ├── write_supp_irf_controls()  → supp_irf_controls_files (Table 5)
   ├── create_irf_data()         → irf_data_nocontrol (raw IRF coordinates)
   ├── create_normalized_irf_data() → irf_data_nocontrol_normalized (normalized 0-50-100)
   ├── create_irf_plots()         → irf_plots_nocontrol (raw scale)
   ├── create_normalized_irf_plots() → irf_plots_nocontrol_normalized
   ├── create_irf_plots() with control → irf_plots_control_trustscore, irf_plots_control_c19risk
   ├── create_normalized_irf_plots() with control → irf_plots_control_trustscore_normalized, irf_plots_control_c19risk_normalized
   ├── write_irf_pattern_classes() → irf_pattern_classes_files (Figure 1)
   ├── write_group_distribution_by_sensitivity() → sensitivity_figure_file (Figure 9)
   └── write_profile_stability()  → profile_stability_file (profile change within persons)

7. Data Export
   ├── export_classified_data()   → cleaned_data/classified.csv (target export_shiny_data)
   ├── export_normalized_classified_data() → cleaned_data/classified_normalized.csv (target export_normalized_shiny_data)
   └── export_abm_profiles()      → cleaned_data/abm_group_profiles.csv and irf_profiles.csv (target export_abm_group_profiles)

8. Report Rendering (Quarto)
   ├── 01_descr_stats.qmd        → 01_descr_stats.html
   ├── 02_sem_analysis.qmd (×8 variants) → SEM_report_*.html
   ├── 03_correlation_analysis.qmd → 03_correlation_analysis.html
   ├── 04_irf_analysis.qmd        → 04_irf_analysis.html
   ├── 05_context_analysis.qmd (×12 contexts) → IRF_report_*.html
   ├── 06_midpoint_analysis.qmd   → 06_midpoint_analysis.html
   ├── 07_train_group_classifier_report.qmd → 07_train_group_classifier_report.html
   └── 08_group_comparison.qmd    → 08_group_comparison.html
```

### Bootstrap Control Flags

Two flags at the top of the `analysis` list in `_targets.R` control the bootstraps:

| Flag | Default | Effect |
|------|---------|--------|
| `bootstrap_enabled` | `TRUE` | Runs the 8 bootstraps the paper reports (combined, mask, distancing and vaccination models, each with its first stage) and writes Figure 2, Tables 3 and 4 and the SEM values in the text |
| `bootstrap_extra_enabled` | `FALSE` | Also bootstraps the four robustness models (costs, media → attitude, trust and risk), each with its first stage; runs only if both flags are `TRUE` |

```r
# In _targets.R:
tar_target(bootstrap_enabled, TRUE),
tar_target(bootstrap_extra_enabled, FALSE),
```

Every bootstrap uses `nboot = 5000` resamples on 8 cores. With `bootstrap_enabled = FALSE`, the bootstrap targets return `NULL`, and Figure 2, Tables 3 and 4 and `tables/sem_text_values.csv` are not written.

### Expected Runtime

Measured on 8 cores:
- The 8 bootstraps the paper reports (`bootstrap_enabled = TRUE`): **69 min** in total.
- A plain `tar_make()` without bootstraps that re-rendered the three main reports (04, 06 and 08), all other targets being up to date: **29 min**.

A first run from scratch builds all targets and renders all reports, so with the default flags it takes at least the sum of both (about 1 h 40 min), depending on the machine. `bootstrap_extra_enabled = TRUE` adds 8 more bootstraps of similar size.

> The classifier step (`classifier/04_train_group_classifier.R` and `reports/07_train_group_classifier_report.qmd`) is **not used in the manuscript** and can be skipped without affecting the reported results.

---

## 6. Generating All Figures

### Quick Start (Minimal Data Scenario)

Once you have downloaded the OSF files into `data/` and `cleaned_data/` as described in [Section 4](#4-data-requirements):

```r
# In R, from the project root:
source("run_targets.R")
```

The pipeline reads the cleaned data and proceeds through all downstream targets, including generating figures and rendering reports.

### Step-by-Step

**1. Open the project in RStudio**

Open jrsoc-interface-pandemic-irf-profiles.Rproj.

**2. Restore packages**

```r
renv::restore()
```

**3. (Optional) Disable bootstrapping**

Bootstrapping is enabled by default. To skip it (Figure 2, Tables 3 and 4 and the SEM values in the text are then not written), edit _targets.R:
```r
tar_target(bootstrap_enabled, FALSE),
```

**4. Run the pipeline**

```r
source("run_targets.R")
```

Or interactively via the RStudio "Packages" pane → "targets" → `tar_visnetwork()` to view the dependency graph.

---

## 7. Figure and Table Replication

Every figure, table and SEM value in the manuscript is written by a pipeline target. Build a single item with `tar_make(<target>)` (upstream targets are built as needed), or everything with `source("run_targets.R")`. Items marked † need `bootstrap_enabled = TRUE` (the default). The `report_*` targets render a Quarto report, which writes the file. The descriptive figures are also written in presentation and web sizes (`plots/presentation/`, `plots/web/`); the table lists the print size. Numbering as in the revised manuscript.

| Manuscript item | Target | Output file |
|-----------------|--------|-------------|
| Figure 1 | `irf_pattern_classes_files` | `plots/irf_pattern_classes.png` (also `.pdf`) |
| Figure 2 † | `fig2_sem_paths_files` | `plots/print/sem/fig2_sem_paths.pdf`, `plots/print/sem/fig2_sem_paths.png` |
| Table 1 | `report_group_comparison` | `tables/groups/tbl_00_group_distribution.tex` |
| Figure 3 | `report_irf_analysis` | `plots/irf/03_irf_regression_curves_clean.png` |
| ***Supplementary material*** | | |
| Figure 4 | `agexgender_quota_plots` | `plots/print/descriptive/quota/AgexGender_Quota_Differences.png` |
| Figure 5 | `state_quota_plots` | `plots/print/descriptive/quota/State_Quota_Comparison.png` |
| Figure 6 | `education_plot` | `plots/print/descriptive/education_distribution.png` |
| Figure 7 | `trust_plot` | `plots/print/descriptive/trust_institutions.png` |
| Figure 8 | `media_plots` | `plots/print/descriptive/media_usage_distribution_media_type.png` |
| Figure 9 | `sensitivity_figure_file` | `plots/print/supp/group_distribution_by_sensitivity.png` |
| Figure 10 | `report_midpoint_analysis` | `plots/midpoints/00_overview_all_scenarios.png` |
| Figure 11 | `report_group_comparison` | `plots/groups/12_stats_age_by_group.png` |
| Figure 12 | `report_group_comparison` | `plots/groups/05_stats_attitude_trust_risk_by_group.png` |
| Table 2 | `report_group_comparison` | `tables/groups/tbl_01_attitude_trust_by_group.tex` |
| Table 3 † | `sem_betas_table_file` | `tables/sem_betas.tex` (values also in `.csv`) |
| Table 4 † | `sem_indicator_table_files` | `tables/sem_indicator_weights.tex` (values also in `.csv`) |
| Table 5 | `supp_irf_controls_files` | `tables/supp_irf_controls.tex` (values also in `.csv`) |
| Table 6 | `report_group_comparison` | `tables/groups/tbl_supp_demographics.tex` (values also in `.csv`) |
| SEM values in the text † | `sem_text_values_file` | `tables/sem_text_values.csv` |
| Profile change within persons | `profile_stability_file` | `tables/profile_stability.csv` |
| Export of the mean IRF profiles per group for an agent-based model | `export_abm_group_profiles` | `cleaned_data/abm_group_profiles.csv`, `irf_profiles.csv` |

---

## 8. Report Generation

All reports are Quarto documents that read pipeline targets via `tar_read()`.

### Full Report Suite

```r
source("run_targets.R")  # runs entire pipeline including reports
```

### Individual Reports

```r
# Descriptive statistics
tar_make(report_descr_stats)

# SEM analysis (all 8 variants)
tar_make(sem_reports)

# Correlation analysis
tar_make(report_corr_analysis)

# IRF overview analysis
tar_make(report_irf_analysis)

# IRF per-context analysis (all 12 contexts)
tar_make(irf_reports)

# Midpoint analysis
tar_make(report_midpoint_analysis)

# Group classifier report
tar_make(report_classifier)

# Group comparison
tar_make(report_group_comparison)
```

### Render Quarto Directly

```bash
# All reports
quarto render reports/

# Single report
quarto render reports/04_irf_analysis.qmd
quarto render reports/05_context_analysis.qmd -P context:Household_Mask -P "name:Household - Mask"
```

---

## 9. Troubleshooting

### Error: `object 'X' not found` when running `tar_read()`

**Cause:** The target hasn't been built yet, or the _targets store path is wrong.

**Fix:**
```r
# Use the correct store path
tar_read(target_name, store = here::here("_targets"))
```

### Error: `cleaned_data/classified.csv does not exist`

**Cause:** The `export_shiny_data` target hasn't run yet.

**Fix:**
```r
tar_make(export_shiny_data)
```

### Pipeline hangs or crashes during bootstrapping

**Cause:** Insufficient RAM for 5000-iteration bootstrap on 8 cores.

**Fix:** Reduce `nboot` or `cores` in _targets.R (with fewer resamples, the confidence intervals differ slightly from the paper):
```r
bootstrap_with_gc(est_aggregated, nboot = 1000, cores = 4)  # instead of 5000/8
```

### Figures not exporting

**Cause:** All formatted figure exports go to `plots/` subdirectories (print/web/presentation), organized by topic (descriptive, irf, midpoints, groups). Reports may additionally store figures in their own `reports/05_context_analysis_files/figure-html/` directories.

**Fix:** Check `plots/` for all figures, or the respective report's figure subdirectory.

### Quarto report rendering fails with `targets` error

**Cause:** `tar_read()` inside a `.qmd` file can't find the target because the _targets store isn't on the search path.

**Fix:** Always open the **project** (jrsoc-interface-pandemic-irf-profiles.Rproj) in RStudio before running Quarto. The .Rprofile loads renv and sets up the correct working directory.

---

## Citation

If you use this code in academic work, please cite the forthcoming paper:

> [Full citation to be added upon acceptance]

---

*Last updated: December 8, 2026*
