# `jrsoc-interface-pandemic-irf-profiles` — Comprehensive Replication Guide

**Analysis code** for a study on how social influence shapes COVID-19 protective behavior intentions in Germany, using **PLS-SEM** and **Influence-Response Function (IRF) analysis**. Submitted to *Journal of the Royal Society Interface*.

---

## Table of Contents

1. Study Overview
2. Repository Structure
3. Prerequisites & Installation
4. Data Requirements
5. Pipeline Overview
6. Generating All Figures
7. Figure Replication Instructions
8. Report Generation
9. Troubleshooting

---

## 1. Study Overview

The study investigates how **social influence** — from household members, friends, coworkers, and the general public — shapes willingness to engage in COVID-19 protective behaviors (mask-wearing, social distancing, vaccination) in Germany.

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

```
ssm-pandemic-irf-profiles/
├── _targets.R               # Main pipeline definition (targets package)
├── run_targets.R            # Entry point: run with tar_make()
├── LICENSE
├── README.md
├── ssm-pandemic-irf-profiles.Rproj
│
├── R/                       # Core R scripts
│   ├── 00_data_wrangling.R  # Data import, merging, cleaning
│   ├── 01_analysis.R        # Descriptive stats & plotting functions
│   ├── 02_export.R          # IRF classification export
│   ├── 03_export_normalized.R  # Normalized IRF classification export
│   ├── create_model.R        # Core PLS-SEM model definition
│   ├── create_model_costs.R
│   ├── create_model_media_attitude.R
│   ├── create_model_media_risk.R
│   ├── create_model_media_trust.R
│   ├── other_functions.R    # Bootstrap helper
│   ├── irf_pattern_classes.R  # Standalone — generates Figure 1 (9 IRF pattern classes schematic)
│   └── variants.R           # Variant & context parameter tables
│
├── reports/                 # Quarto report sources (rendered HTML is gitignored)
│   ├── 01_descr_stats.qmd
│   ├── 02_sem_analysis.qmd
│   ├── 03_correlation_analysis.qmd
│   ├── 04_irf_analysis.qmd
│   ├── 05_context_analysis.qmd
│   ├── 06_midpoint_analysis.qmd
│   ├── 07_train_group_classifier_report.qmd
│   └── 08_group_comparison.qmd
│
├── classifier/                # Not used in the manuscript; kept for reference
│   └── 04_train_group_classifier.R  # Group classifier training
│
├── _targets/               # Pipeline metadata (gitignored contents)
├── data/                   # Download quota files from OSF — see Section 4
├── cleaned_data/           # Download pre-cleaned and classified data from OSF — see Section 4
└── renv/                   # Package version lockfile
```

---

## 3. Prerequisites & Installation

### Software Requirements

- **R ≥ 4.3.0**
- **RStudio** (recommended) or any R-capable editor
- **Quarto** (for rendering `.qmd` reports) — download from https://quarto.org

### R Package Dependencies

The pipeline manages dependencies via renv. After cloning the repository:

```r
# Open the project in RStudio (ssm-pandemic-irf-profiles.Rproj)
# Then run:

renv::restore()
```

This will install all packages at the versions locked in renv.lock.

**Core packages used:**
| Package | Purpose |
|---------|---------|
| `targets` | Reproducible pipeline |
| `seminr` | PLS-SEM estimation |
| `tidyverse` | Data manipulation |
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
   ├── create_model() × 4         → model_aggregated, model_mask, model_distancing, model_vaccination
   ├── estimate_pls() × 4         → est_aggregated, est_mask, est_distancing, est_vaccination
   └── summary() × 4             → sum_aggregated, etc.

4. Bootstrap Validation (if bootstrap_enabled = TRUE)
   ├── bootstrap_with_gc() × 4 + first-stage × 4 → bst_*, bst_fs_*
   └── summary() × 8             → sum_bst_*, sum_bst_fs_*

5. Additional Models
   ├── create_model_costs()       → model_costs (one-time vs. repeated costs)
   ├── create_model_media_attitude() → model_media_attitude
   ├── create_model_media_trust()  → model_media_trust
   ├── create_model_media_risk()  → model_media_risk
   └── estimate_pls() + bootstrap for each

6. IRF Analysis
   ├── add_trust_scores()         → data_with_trust_scores
   ├── add_c19_risk()             → data_with_trust_scores_and_c19_risk
   ├── improve_irf_models()      → find_best_control
   ├── create_irf_data()         → irf_data_nocontrol (raw IRF coordinates)
   ├── create_normalized_irf_data() → irf_data_nocontrol_normalized (normalized 0-50-100)
   ├── create_irf_plots()         → irf_plots_nocontrol (raw scale)
   ├── create_normalized_irf_plots() → irf_plots_nocontrol_normalized
   ├── create_irf_plots() with control → irf_plots_control_trustscore, irf_plots_control_c19risk
   └── create_normalized_irf_plots() × 3 (normalized versions)

7. Data Export for Shiny App
   ├── export_classified_data()   → cleaned_data/classified.csv
   └── export_normalized_classified_data() → cleaned_data/classified_normalized.csv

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

### Expected Runtime

Running the full pipeline (without bootstrapping) takes **at least ~30 minutes**, depending on the machine, available cores, and whether targets are being built from scratch or reused from cache. Enabling bootstrapping increases this substantially.

> The classifier step (`classifier/04_train_group_classifier.R` and `reports/07_train_group_classifier_report.qmd`) is **not used in the manuscript** and can be skipped without affecting the reported results.

### Bootstrap Control Flag

Bootstrapping is **disabled by default** (`bootstrap_enabled <- FALSE`) to save computation time. To enable:

```r
# In _targets.R, line ~40:
tar_target(bootstrap_enabled, TRUE),  # or FALSE to disable
```

With 5000 iterations and 8 cores, bootstrapping adds ~2–4 hours of compute time.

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

Open ssm-pandemic-irf-profiles.Rproj.

**2. Restore packages**

```r
renv::restore()
```

**3. (Optional) Enable bootstrapping**

Edit _targets.R:
```r
tar_target(bootstrap_enabled, TRUE),
```

**4. Run the pipeline**

```r
source("run_targets.R")
```

Or interactively via the RStudio "Packages" pane → "targets" → `tar_visnetwork()` to view the dependency graph.

---

## 7. Figure Replication Instructions

Below are detailed instructions for replicating each figure in figures. Figures in plots subdirectories are generated by Quarto reports and saved at higher resolution in multiple formats (print/presentation/web).

---

### 7.0 Figure 1 — IRF Pattern Classes Schematic

#### `plots/irf_pattern_classes.png` / `.pdf`

**What it is:** A 3 × 3 schematic of the nine possible IRF pattern classes (decreasing / unchanged / increasing response on each side of the baseline), colour-coded by the five profile labels (Conformers, Individualists, Rationalists, Overprotectors, Risk-Takers). Pure profiles are labelled in bold, partial profiles in italic. This is **Figure 1** in the manuscript.

**Source:** [R/irf_pattern_classes.R](R/irf_pattern_classes.R) — standalone script, not wired into the `targets` pipeline.

**Replicate manually:**
```r
source(here::here("R", "irf_pattern_classes.R"))
```

**Output locations:**
- `plots/irf_pattern_classes.png`
- `plots/irf_pattern_classes.pdf` (cairo)

---

### 7.1 Sample Quality Figures

#### Age and State Quota Comparison Plots

**What it is:** Bar charts comparing the sample's age×gender and state distributions against target quotas.

**Source:** _targets.R → `tar_target(agexgender_quota_plots, ...)` and `tar_target(state_quota_plots, ...)`

**Replicate manually:**
```r
source("_targets.R")
tar_make(agexgender_quota_plots)
tar_make(state_quota_plots)
```

These plots are rendered inside `01_descr_stats.qmd`, so running `tar_make(report_descr_stats)` generates them.

**Output location:** Inside `reports/01_descr_stats_files/figure-html/` or via Quarto cross-references.

---

### 7.2 Descriptive Distribution Figures

#### `education_distribution.png`

**What it is:** Horizontal bar chart of educational qualification distribution (German → English labels), with percentage annotations.

**Source:** _targets.R → `tar_target(education_plot, fixed_other_complete_data %>% plot_education_data(export = TRUE))`

**Underlying function:** 01_analysis.R → `plot_education_data()`

**Replicate manually:**
```r
library(targets)
library(tidyverse)
source("_targets.R")

# Load cleaned data
data_file <- here("cleaned_data", "fixed_other_complete_data.rds")
data <- readRDS(data_file)

# Generate and export plot
p <- plot_education_data(data, export = TRUE, name = "education_distribution",
                         width = 2400, height = 1200)
```

**Output location:** `plots/print/descriptive/education_distribution.png` (local only; not committed)

---

#### `trust_institutions.png`

**What it is:** Stacked bar chart showing trust levels (1–5 + "NA") across 12 German health/government institutions.

**Source:** _targets.R → `tar_target(trust_plot, fixed_other_complete_data %>% plot_trust_institutions(export = TRUE))`

**Underlying function:** 01_analysis.R → `plot_trust_institutions()`

**Replicate manually:**
```r
p <- plot_trust_institutions(data, export = TRUE, name = "trust_institutions")
```

**Output location:** `plots/print/descriptive/trust_institutions.png` (local only)

---

#### `media_usage_distribution_frequency.png`

**What it is:** Stacked bar chart comparing Traditional vs. New media usage frequency distributions.

**Source:** _targets.R → `tar_target(media_plots, fixed_other_complete_data %>% plot_media_data(export = TRUE))`

**Underlying function:** 01_analysis.R → `plot_media_data()` → `p1`

**Replicate manually:**
```r
p <- plot_media_data(data, export = TRUE, name = "media_usage_distribution")
# p1 = frequency comparison plot
```

**Output locations:**
- `plots/print/descriptive/media_usage_distribution_frequency.png` (local only)
- `plots/print/descriptive/media_usage_distribution_media_type.png`
- `plots/print/descriptive/media_usage_distribution_media_group.png`

---

### 7.3 IRF Analysis Figures

#### `plots/irf/03_irf_regression_curves_clean.png`

**What it is:** Faceted grid (4 social contexts × 3 behaviors) showing **best-fit (quadratic) regression curves** for each IRF group, with individual participant trajectories shown as faint lines in the background.

**Source:** 04_irf_analysis.qmd → section "Normalized Regression Curves for All Groups" → chunk using `classified_normalized.csv`

**Replicate manually:**
```r
# Load the normalized classified data
df <- read.csv(here("cleaned_data", "classified_normalized.csv"))

# Transform to long format (low/mid/high x/y coordinates)
df_long <- df %>%
  mutate(id = row_number()) %>%
  pivot_longer(
    cols = matches("^(low|mid|high)_[xy]_"),
    names_to = c("scenario", ".value", "context"),
    names_pattern = "^(low|mid|high)_([xy])_(.*)$"
  ) %>%
  pivot_longer(
    cols = matches("^group_.*_s2$"),
    names_to = "group_context",
    values_to = "group"
  ) %>%
  mutate(
    group_context = str_remove(group_context, "^group_"),
    group_context = str_remove(group_context, "_s2$")
  ) %>%
  filter(context == group_context) %>%
  select(-group_context) %>%
  filter(!is.na(group)) %>%
  separate(context, into = c("social_context", "measure"), sep = "_", remove = FALSE) %>%
  mutate(
    x = case_when(scenario == "low" ~ 0, scenario == "mid" ~ 50,
                  scenario == "high" ~ 100, TRUE ~ as.numeric(x)),
    group = factor(group, levels = c("pos-inf", "no-inf", "neg-inf", "pos-neg", "neg-pos"))
  )

# Plot
p <- ggplot(df_long, aes(x = x, y = y)) +
  geom_line(aes(group = id, color = group), alpha = 0.1, linewidth = 0.3) +
  geom_smooth(aes(color = group, group = group),
              method = "lm", formula = y ~ poly(x, 2, raw = TRUE),
              se = FALSE, linewidth = 1.5) +
  facet_grid(social_context ~ measure) +
  scale_color_viridis_d(name = "Group") +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100)) +
  labs(
    title = "Normalized IRF Regression Curves by Group",
    x = "Perception of others' willingness (normalized: 0=Low, 50=Mid, 100=High)",
    y = "Participants' willingness to engage in protective behaviors"
  ) +
  theme_minimal(base_size = 11)

ggsave("plots/irf/03_irf_regression_curves_clean.png",
       plot = p, width = 12, height = 10, dpi = 300)
```

**Output location:** `plots/irf/03_irf_regression_curves_clean.png` (local only)

The report (04_irf_analysis.qmd) also generates:
- `plots/irf/01_irf_regression_curves_with_trajectories.png` — with individual trajectories
- `plots/irf/02_irf_regression_curves_with_se.png` — with confidence bands

---

#### `plots/midpoints/00_overview_all_scenarios.png`

**What it is:** Scatter plot of all 12 contexts (social context × behavior) showing the **midpoints** (group mean `mid_x`, `mid_y` coordinates) for each IRF group, with a diagonal reference line (y=x).

**Source:** `reports/06_midpoint_analysis.qmd` → chunk "Plot mid points" → `plots/midpoints/00_overview_all_scenarios.png`

**Replicate manually:**
```r
library(targets)
source("_targets.R")

# Load the classified data
s2 <- read.csv(here("cleaned_data", "classified.csv")) %>%
  select(1:54, starts_with("mid"), ends_with("s2"))

# Add scores
source(here("R", "01_analysis.R"))  # for add_trust_scores, add_c19_risk, add_attitude_scores
s2 <- add_trust_scores(s2)
s2 <- add_c19_risk(s2)
s2 <- add_attitude_scores(s2)

# Define scenarios
scenarios <- list(
  list(context = "Household", behavior = "Mask"),
  list(context = "Household", behavior = "Distancing"),
  list(context = "Household", behavior = "Vaccination"),
  list(context = "Friends", behavior = "Mask"),
  # ... all 12 combinations
)

# Build plot data
plot_data <- map_dfr(scenarios, function(sc) {
  s2 %>%
    select(
      mid_x = all_of(paste0("mid_x_", sc$context, "_", sc$behavior)),
      mid_y = all_of(paste0("mid_y_", sc$context, "_", sc$behavior)),
      group = all_of(paste0("group_", sc$context, "_", sc$behavior, "_s2")),
      attitude_score, trust_score, c19_risk,
      Gender, AgeCurrent, State, HiContactJob, RuralUrban_RuralUrban, LeftRight_LeftRight
    ) %>%
    mutate(context = sc$context, behavior = sc$behavior)
}) %>%
  filter(!is.na(mid_x) & !is.na(mid_y) & !is.na(group) & !is.na(AgeCurrent)) %>%
  mutate(
    group    = factor(group, levels = c("no-inf", "pos-inf", "neg-inf", "pos-neg", "neg-pos")),
    context  = factor(context, levels = c("Household", "Friends", "Work", "Country")),
    behavior = factor(behavior, levels = c("Mask", "Distancing", "Vaccination"))
  )

# Display-only relabel — keep the underlying factor level "Work" so any
# context == "Work" filters still match.
context_display_map <- c(Household = "Household", Friends = "Friends",
                         Work = "Coworkers", Country = "Country")

summary_data <- plot_data %>%
  group_by(context, behavior, group) %>%
  summarise(mean_x = mean(mid_x), mean_y = mean(mid_y), .groups = "drop")

group_labels <- c(
  "no-inf"  = "No influence ('Individualists')",
  "pos-inf" = "Positive influence ('Conformers')",
  "neg-inf" = "Negative influence ('Rationalists')",
  "pos-neg" = "Positive–Negative ('Overprotectors')",
  "neg-pos" = "Negative–Positive ('Risk-Takers')"
)

p <- ggplot() +
  annotate("segment", x = 0, y = 0, xend = 100, yend = 100, color = "black", linewidth = 0.5) +
  geom_point(data = plot_data, aes(x = mid_x, y = mid_y, color = group), alpha = 0.08, size = 1.2) +
  geom_point(data = summary_data, aes(x = mean_x, y = mean_y, color = group), size = 3.5) +
  facet_grid(rows = vars(context), cols = vars(behavior), switch = "y",
             labeller = labeller(context = context_display_map)) +
  scale_color_viridis_d(name = "Group", labels = group_labels) +
  guides(color = guide_legend(override.aes = list(linetype = NA, size = 3))) +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100)) +
  scale_x_continuous(breaks = c(0, 25, 50, 75, 100)) +
  scale_y_continuous(breaks = c(0, 25, 50, 75, 100)) +
  labs(
    title = "IRF midpoints by group across all 12 contexts",
    subtitle = "Faint points = individuals; large points = group means",
    x = "Perception of others' willingness",
    y = "Participants' willingness"
  ) +
  theme_minimal(base_size = 11)

ggsave(here("plots", "midpoints", "00_overview_all_scenarios.png"),
       plot = p, width = 12, height = 10, dpi = 300)
```

**Output location:** `plots/midpoints/00_overview_all_scenarios.png` (local only)

The midpoint analysis report generates per-scenario plots as well:
- 01_attitude_Household_Mask.png
- 01_attitude_Friends_Mask.png (etc. for all 12 scenarios)
- 01_attitude_overview.png
- `plots/midpoints/01_trust_*.png` (12 plots)
- `plots/midpoints/01_c19_risk_*.png` (12 plots)

---

#### `bst_aggregated.png`

**What it is:** Bootstrap results for the aggregated PLS-SEM model, showing path coefficient confidence intervals.

**Source:** _targets.R → `tar_target(bst_aggregated, bootstrap_with_gc(est_aggregated, nboot = 5000, cores = 8))` (only if `bootstrap_enabled = TRUE`)

**Replicate manually:**
```r
# First ensure bootstrap_enabled = TRUE in _targets.R
tar_target(bootstrap_enabled, TRUE)

# Then run the bootstrap target
tar_make(bst_aggregated)

# The actual plot is rendered in reports/02_sem_analysis.qmd
# Render it:
tar_make(report_sem_reports)  # This renders all SEM variant reports
```

**Output location:** Generated by Quarto in reports directory; paths set by `seminr` bootstrap summary

---

### 7.4 Group Comparison Figures

#### `05_stats_attitude_trust_risk_by_group.png`

**What it is:** Statistical comparison of attitude score, trust score, and C19 risk across the 5 IRF groups.

**Source:** 08_group_comparison.qmd → section "Demographic and Psychological Profile by Group"

**Replicate manually:**
```r
# The group comparison report generates these figures
tar_make(report_group_comparison)
```

Or by running the Quarto file directly:
```bash
quarto render reports/08_group_comparison.qmd
```

**Output locations:** groups — multiple plots including:
- `05_stats_attitude_trust_risk_by_group.png`
- Various group distribution plots

---

#### `12_stats_age_by_group.png`

**What it is:** Age distribution box plots by IRF group (per context), generated in 05_context_analysis.qmd for each of the 12 contexts.

**Source:** 05_context_analysis.qmd → chunk `fig-age-by-group`

**Replicate manually:**
```r
# Render all 12 context-specific IRF reports
tar_make(irf_reports)
```

This renders 05_context_analysis.qmd 12 times (once per context parameter), producing per-context HTML reports and figures.

**Output locations:** Within each context's HTML report directory, e.g. `reports/05_context_analysis_files/figure-html/Household_Mask-*.png`

---

### 7.5 Summary Table of All Figures

All output files below are **local-only** (generated at runtime, not committed to the repo).

| Figure File | Generated By | Local Output Directory |
|------------|--------------|----------------------|
| `irf_pattern_classes.png` / `.pdf` (**Figure 1**) | `R/irf_pattern_classes.R` (standalone) | `plots/` |
| `Descriptive_Plots_Age.png` | `plot_descriptives()` → p1 | `plots/{print,web,presentation}/descriptive/` |
| `Descriptive_Plots_Job.png` | `plot_descriptives()` → p2 | `plots/{print,web,presentation}/descriptive/` |
| `Descriptive_Plots_Politics.png` | `plot_descriptives()` → p3 | `plots/{print,web,presentation}/descriptive/` |
| `Descriptive_Plots_RuralUrban.png` | `plot_descriptives()` → p4 | `plots/{print,web,presentation}/descriptive/` |
| `Descriptive_Plots_Household.png` | `plot_descriptives()` → p5 | `plots/{print,web,presentation}/descriptive/` |
| `education_distribution.png` | `plot_education_data()` | `plots/{print,web,presentation}/descriptive/` |
| `trust_institutions.png` | `plot_trust_institutions()` | `plots/{print,web,presentation}/descriptive/` |
| `media_usage_distribution_frequency.png` | `plot_media_data()` → p1 | `plots/{print,web,presentation}/descriptive/` |
| `media_usage_distribution_media_type.png` | `plot_media_data()` → p2 | `plots/{print,web,presentation}/descriptive/` |
| `media_usage_distribution_media_group.png` | `plot_media_data()` → p3 | `plots/{print,web,presentation}/descriptive/` |
| `C19_Responses.png` | `plot_c19()` | `plots/{print,web,presentation}/descriptive/` |
| `00_group_distribution.png` | `plot_group_distribution()` | `plots/groups/` |
| `05_stats_attitude_trust_risk_by_group.png` | `08_group_comparison.qmd` | `plots/groups/` |
| `00_overview_all_scenarios.png` | `06_midpoint_analysis.qmd` | `plots/midpoints/` |
| `01_attitude_*.png` (12 files) | `06_midpoint_analysis.qmd` | `plots/midpoints/` |
| `02_trust_*.png` (12 files) | `06_midpoint_analysis.qmd` | `plots/midpoints/` |
| `03_risk_*.png` (12 files) | `06_midpoint_analysis.qmd` | `plots/midpoints/` |
| `plots/irf/01_irf_regression_curves_with_trajectories.png` | `04_irf_analysis.qmd` | `plots/irf/` |
| `plots/irf/02_irf_regression_curves_with_se.png` | `04_irf_analysis.qmd` | `plots/irf/` |
| `plots/irf/03_irf_regression_curves_clean.png` | `04_irf_analysis.qmd` | `plots/irf/` |
| `*-*.png` in context report dirs | `05_context_analysis.qmd` (×12 contexts) | `reports/{context}_files/figure-html/` |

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
tar_make(report_sem_reports)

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
quarto render reports/06_midpoint_analysis.qmd --execute-params '{"context": "Household", "name": "Household - Mask"}'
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

**Fix:** Reduce `nboot` or `cores` in _targets.R:
```r
bootstrap_with_gc(est_aggregated, nboot = 1000, cores = 4)  # instead of 5000/8
```

### Figures not exporting

**Cause:** All formatted figure exports go to `plots/` subdirectories (print/web/presentation), organized by topic (descriptive, irf, midpoints, groups). Reports may additionally store figures in their own `reports/05_context_analysis_files/figure-html/` directories.

**Fix:** Check `plots/` for all figures, or the respective report's figure subdirectory.

### Quarto report rendering fails with `targets` error

**Cause:** `tar_read()` inside a `.qmd` file can't find the target because the _targets store isn't on the search path.

**Fix:** Always open the **project** (ssm-pandemic-irf-profiles.Rproj) in RStudio before running Quarto. The .Rprofile loads renv and sets up the correct working directory.

---

## Citation

If you use this code in academic work, please cite the forthcoming paper:

> [Full citation to be added upon acceptance]

---

*Last updated: July 24, 2026*
