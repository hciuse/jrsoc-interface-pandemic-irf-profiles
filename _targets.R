# Load packages required to define the pipeline:
library(targets)
library(tarchetypes)
library(seminr)
library(tibble)

set.seed(20112024) # set seed for reproducibility

# Set target options:
tar_option_set(
  packages = c(
    # Packages that your targets need for their tasks.
    "tibble",
    "tidyverse",
    "here",
    "summarytools",
    "lme4",
    "nlme",
    "Matrix",
    "seminr",
    "ggnewscale",
    "ggpattern",
    "viridis",
    "ggbeeswarm",
    "scales",
    "kableExtra",
    "ggsignif"
  )
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()
tar_source("R/other_functions.R") # Source other scripts as needed.

# Figure folder: write_irf_pattern_classes() (Figure 1) writes into it without
# creating it, and in a fresh clone that target is built first
dir.create(here::here("plots"), showWarnings = FALSE)

raw_data_available <- file.exists(here::here("data", "2024-10-30-COMPLETE-survey_452613_R_data_file.csv"))

# Public-data mode: only the public dataset of the data record is present, neither
# the raw export nor the cleaned data. fixed_other_complete_data is rebuilt from it
# (read_public_data(), R/10_public_data.R), and every target that needs a column
# the public dataset leaves out is replaced by public_mode_skip(), which says why.
public_mode <- !raw_data_available &&
  !file.exists(here::here("cleaned_data", "fixed_other_complete_data.rds")) &&
  file.exists(here::here("public_data", "obbs_public.csv"))

# Data wrangling ----
if (raw_data_available) {
  data_prep <- list(
    
    ## Merge datasets ----
    tar_target(merged_data, data %>% merge_datasets(data2)),
    
    ## Extract Job columns where Job_other was used and nothing else ----
    tar_target(job_other, merged_data %>% extract_job_other()),
    
    ## Extract timing data ----
    tar_target(timing_data, merged_data %>% extract_timing()),
    
    ## Keep only complete answers that did not fail any attention checks and remove timing data, rename "MeasuresSelf_Distance" to "MeasuresSelf_Distancing" ----
    tar_target(raw_complete_data, merged_data %>% get_complete_data()),
    
    ## Fix "other" columns ----
    tar_target(fixed_other_complete_data, raw_complete_data %>% fix_other()),
    
    ## Save data ----
    tar_target(
      save_files,
      save_data(timing_data, raw_complete_data, fixed_other_complete_data),
      format = "file"
    )
  )
} else if (public_mode) {
  data_prep <- list(
    tar_target(public_data_file, "public_data/obbs_public.csv", format = "file"),
    tar_target(public_codebook_file, "public_data/obbs_public_codebook.csv", format = "file"),
    tar_target(fixed_other_complete_data, read_public_data(public_data_file, public_codebook_file))
  )
} else {
  data_prep <- list(
    tar_target(
      fixed_other_complete_data_file,
      here::here("cleaned_data", "fixed_other_complete_data.rds"),
      format = "file"
    ),
    tar_target(fixed_other_complete_data, readRDS(fixed_other_complete_data_file))
  )
}

analysis <- list(
  
  tar_target(bootstrap_enabled, TRUE),  # Control flag to enable/disable bootstrapping
  # Bootstraps of the robustness models (costs, media) and their summaries run
  # only if both flags are TRUE
  tar_target(bootstrap_extra_enabled, FALSE),

  # Descriptive statistics ----
  # These are function transformations - add hash = TRUE to prevent rerunning when function internals change
  
  ## Gender, Age, Job, LeftRight, RuralUrban, Household size ----
  
  # Public-data mode: needs AgeCurrent, EducationGeneral, EducationVocational, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("descr_stats", c("AgeCurrent", "EducationGeneral", "EducationVocational", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_target(
    descr_stats,
    fixed_other_complete_data %>% generate_descr_stats(),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  # plot descriptive data
  # Public-data mode: needs AgeCurrent, LeftRight_LeftRight, RuralUrban_RuralUrban, HouseholdSize
  if (public_mode) public_mode_skip("descriptive_plots", c("AgeCurrent", "LeftRight_LeftRight", "RuralUrban_RuralUrban", "HouseholdSize")) else
  tar_target(
    descriptive_plots,
    fixed_other_complete_data %>% plot_descriptives(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  ## Quota comparison ----
  
  ### AgexGenderQuota ----
  
  tar_target(
    agexgender_quota,
    compare_agexgender_quotas(
      here("data", "agexgender_quotas.csv"),
      fixed_other_complete_data
    ),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    agexgender_quota_plots,
    visualize_agexgender_quota_comparison(agexgender_quota, export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  ### State quota ----
  
  tar_target(
    state_quota,
    compare_state_quotas(here("data", "state_quotas.csv"), fixed_other_complete_data),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    state_quota_plots,
    visualize_state_quota_comparison(state_quota, export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  ## Education ----
  
  # Public-data mode: needs EducationGeneral, EducationVocational
  if (public_mode) public_mode_skip("education_plot", c("EducationGeneral", "EducationVocational")) else
  tar_target(
    education_plot,
    fixed_other_complete_data %>% plot_education_data(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  ## Media consumption ----
  
  tar_target(
    media_plots,
    fixed_other_complete_data %>% plot_media_data(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  ## Trust in institutions, C19  ----
  
  # Institution names from the label table (as in the indicator table); depend = TRUE
  # so that a label change (or a change to the function) rebuilds the figure.
  # 2400 x 1800 px at print size (8 x 6 in) for the wrapped names
  tar_target(
    trust_plot,
    fixed_other_complete_data %>% plot_trust_institutions(
      labels = read_csv(sem_indicator_labels_file, show_col_types = FALSE),
      export = TRUE,
      height = 1800
    ),
    format = "rds",
    cue = tar_cue(depend = TRUE, command = TRUE)
  ),
  
  tar_target(
    c19_plot,
    fixed_other_complete_data %>% plot_c19(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  # Analyses:   ----
  
  ## H1: Prepare SEM data ----
  tar_target(
    sem_data,
    fixed_other_complete_data %>% prepare_sem_data(),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),

  ## H1: Mean-replace missing values once on the full sample ----
  # seminr's own rule (seminr::mean_replacement, which estimate_pls() applies
  # by default), so the point estimates are unchanged. Imputing once lets
  # bootstrap_model() resample complete rows: inside the bootstrap, seminr
  # discards every resample that raises mean_replacement()'s warning for
  # indicators with more than 5 % missing values (MeasuresHousehold_*, 6.3 %;
  # MeasuresWork_*, 24.3 %), which made every higher-order bootstrap fail.
  # The warnings are recorded once here, in the target's metadata.
  tar_target(
    sem_data_imputed,
    seminr::mean_replacement(sem_data)
  ),
  
  ## H1: Create models for each variation of MeasuresSelf ----
  # Model creation should be separate from data to avoid unnecessary reruns
  
  tar_target(model_aggregated, create_model(
    c(
      "MeasuresSelf_Mask",
      "MeasuresSelf_Distancing",
      "MeasuresSelf_Vaccination"
    )
  ), cue = tar_cue(mode = "never")),
  
  tar_target(
    model_mask,
    create_model("MeasuresSelf_Mask"),
    cue = tar_cue(mode = "never")
  ),
  
  tar_target(
    model_distancing,
    create_model("MeasuresSelf_Distancing"),
    cue = tar_cue(mode = "never")
  ),
  
  tar_target(
    model_vaccination,
    create_model("MeasuresSelf_Vaccination"),
    cue = tar_cue(mode = "never")
  ),
  
  ## H1: Estimate PLS models ----
  # These depend on both model and data, but we want to avoid rerunning just because model function changed
  
  tar_target(
    est_aggregated,
    estimate_pls(sem_data_imputed, model = model_aggregated),
    cue = tar_cue(depend = TRUE, command = FALSE),
    format = "rds"
  ),
  
  tar_target(
    est_mask,
    estimate_pls(sem_data_imputed, model = model_mask),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(
    est_distancing,
    estimate_pls(sem_data_imputed, model = model_distancing),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(
    est_vaccination,
    estimate_pls(sem_data_imputed, model = model_vaccination),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  ## H1: Summarize results ----
  
  tar_target(sum_aggregated, summary(est_aggregated), format = "rds"),
  
  tar_target(sum_mask, summary(est_mask), format = "rds"),
  
  tar_target(sum_distancing, summary(est_distancing), format = "rds"),
  
  tar_target(sum_vaccination, summary(est_vaccination), format = "rds"),
  
  ## H1: Bootstrap models ----
  # These are computationally expensive, so we especially want to avoid rerunning
  
  tar_target(bst_aggregated, if (bootstrap_enabled) {
    bootstrap_with_gc(est_aggregated, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(bst_mask, if (bootstrap_enabled) {
    bootstrap_with_gc(est_mask, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(bst_distancing, if (bootstrap_enabled) {
    bootstrap_with_gc(est_distancing, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(bst_vaccination, if (bootstrap_enabled) {
    bootstrap_with_gc(est_vaccination, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  ## H1: Summarize bootstrap results ----
  
  tar_target(sum_bst_aggregated, if (bootstrap_enabled) {
    summary(bst_aggregated)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_mask, if (bootstrap_enabled) {
    summary(bst_mask)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_distancing, if (bootstrap_enabled) {
    summary(bst_distancing)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_vaccination, if (bootstrap_enabled) {
    summary(bst_vaccination)
  } else {
    NULL
  }, format = "rds"),
  
  ## H1: Bootstrap first stage models ----
  
  tar_target(
    bst_fs_aggregated,
    if (bootstrap_enabled) {
      bootstrap_with_gc(est_aggregated$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(bst_fs_mask, if (bootstrap_enabled) {
    bootstrap_with_gc(est_mask$first_stage_model,
                      nboot = 5000,
                      cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(
    bst_fs_distancing,
    if (bootstrap_enabled) {
      bootstrap_with_gc(est_distancing$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(
    bst_fs_vaccination,
    if (bootstrap_enabled) {
      bootstrap_with_gc(est_vaccination$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  ## H1: Summarize bootstrap first stage results ----
  
  tar_target(sum_bst_fs_aggregated, if (bootstrap_enabled) {
    summary(bst_fs_aggregated)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_fs_mask, if (bootstrap_enabled) {
    summary(bst_fs_mask)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_fs_distancing, if (bootstrap_enabled) {
    summary(bst_fs_distancing)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(sum_bst_fs_vaccination, if (bootstrap_enabled) {
    summary(bst_fs_vaccination)
  } else {
    NULL
  }, format = "rds"),

  ## H1: Figure 2 and supplementary indicator-weight table (Referee 1) ----
  # Construct-level path figure and indicator-level table of the bootstrapped
  # combined model (functions in R/05_sem_figure_table.R). Like the bootstrap
  # targets, nothing is written while bootstrap_enabled is FALSE.

  # English indicator labels (hand-written input, drafted from the questionnaire)
  tar_target(
    sem_indicator_labels_file,
    "tables/sem_indicator_labels.csv",
    format = "file"
  ),

  tar_target(fig2_sem_paths_files, if (bootstrap_enabled) {
    write_sem_path_figure(
      bst_aggregated,
      sum_bst_aggregated,
      png_file = "plots/print/sem/fig2_sem_paths.png",
      pdf_file = "plots/print/sem/fig2_sem_paths.pdf"
    )
  } else {
    NULL
  }, format = "file"),

  tar_target(sem_indicator_table_files, if (bootstrap_enabled) {
    write_sem_indicator_table(
      sum_bst_aggregated,
      sum_bst_fs_aggregated,
      labels = read_csv(sem_indicator_labels_file, show_col_types = FALSE),
      tex_file = "tables/sem_indicator_weights.tex",
      csv_file = "tables/sem_indicator_weights.csv"
    )
  } else {
    NULL
  }, format = "file"),

  ## H1: Supplementary Table 3 (tab:betas) and the SEM numbers in the text (Referee 1) ----
  # From the cached bootstrap results (functions in R/06_sem_betas_text_values.R).
  tar_target(sem_betas_table_file, if (bootstrap_enabled) {
    write_sem_betas_table(
      sum_bst = list(aggregated = sum_bst_aggregated, mask = sum_bst_mask,
                     distancing = sum_bst_distancing, vaccination = sum_bst_vaccination),
      bst = list(aggregated = bst_aggregated, mask = bst_mask,
                 distancing = bst_distancing, vaccination = bst_vaccination),
      tex_file = "tables/sem_betas.tex",
      csv_file = "tables/sem_betas.csv"
    )
  } else {
    NULL
  }, format = "file"),

  tar_target(sem_text_values_file, if (bootstrap_enabled) {
    write_sem_text_values(
      bst = list(aggregated = bst_aggregated, mask = bst_mask,
                 distancing = bst_distancing, vaccination = bst_vaccination),
      sum_bst = list(aggregated = sum_bst_aggregated, mask = sum_bst_mask,
                     distancing = sum_bst_distancing, vaccination = sum_bst_vaccination),
      sum_bst_fs = list(aggregated = sum_bst_fs_aggregated, mask = sum_bst_fs_mask),
      csv_file = "tables/sem_text_values.csv"
    )
  } else {
    NULL
  }, format = "file"),

  ## H1/H2: create additional model with one time costs (vacc) and repeated costs (mask) ----
  
  tar_target(model_costs, create_model_costs(
    c(
      "MeasuresSelf_Mask",
      "MeasuresSelf_Distancing",
      "MeasuresSelf_Vaccination"
    )
  ), cue = tar_cue(mode = "never")),
  
  tar_target(
    est_costs,
    estimate_pls(sem_data_imputed, model = model_costs),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_costs, summary(est_costs), format = "rds"),
  
  tar_target(bst_costs, if (bootstrap_enabled && bootstrap_extra_enabled) {
    bootstrap_with_gc(est_costs, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(sum_bst_costs, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_costs)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(bst_fs_costs, if (bootstrap_enabled && bootstrap_extra_enabled) {
    bootstrap_with_gc(est_costs$first_stage_model,
                      nboot = 5000,
                      cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(sum_bst_fs_costs, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_fs_costs)
  } else {
    NULL
  }, format = "rds"),
  
  ## H1/H2: Create additional models with Mediafreq -> Attitude/Trust/RiskPercpetion ----
  
  tar_target(
    model_media_attitude,
    create_model_media_attitude(
      c(
        "MeasuresSelf_Mask",
        "MeasuresSelf_Distancing",
        "MeasuresSelf_Vaccination"
      )
    ),
    cue = tar_cue(mode = "never")
  ),
  
  tar_target(
    est_media_attitude,
    estimate_pls(sem_data_imputed, model = model_media_attitude),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_media_attitude, summary(est_media_attitude), format = "rds"),
  
  tar_target(
    bst_media_attitude,
    if (bootstrap_enabled && bootstrap_extra_enabled) {
      bootstrap_with_gc(est_media_attitude, nboot = 5000, cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_bst_media_attitude, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_media_attitude)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(
    bst_fs_media_attitude,
    if (bootstrap_enabled && bootstrap_extra_enabled) {
      bootstrap_with_gc(est_media_attitude$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_bst_fs_media_attitude, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_fs_media_attitude)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(
    model_media_trust,
    create_model_media_trust(
      c(
        "MeasuresSelf_Mask",
        "MeasuresSelf_Distancing",
        "MeasuresSelf_Vaccination"
      )
    ),
    cue = tar_cue(mode = "never")
  ),
  
  tar_target(
    est_media_trust,
    estimate_pls(sem_data_imputed, model = model_media_trust),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_media_trust, summary(est_media_trust), format = "rds"),
  
  tar_target(bst_media_trust, if (bootstrap_enabled && bootstrap_extra_enabled) {
    bootstrap_with_gc(est_media_trust, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(sum_bst_media_trust, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_media_trust)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(
    bst_fs_media_trust,
    if (bootstrap_enabled && bootstrap_extra_enabled) {
      bootstrap_with_gc(est_media_trust$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_bst_fs_media_trust, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_fs_media_trust)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(
    model_media_risk,
    create_model_media_risk(
      c(
        "MeasuresSelf_Mask",
        "MeasuresSelf_Distancing",
        "MeasuresSelf_Vaccination"
      )
    ),
    cue = tar_cue(mode = "never")
  ),
  
  tar_target(
    est_media_risk,
    estimate_pls(sem_data_imputed, model = model_media_risk),
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_media_risk, summary(est_media_risk), format = "rds"),
  
  tar_target(bst_media_risk, if (bootstrap_enabled && bootstrap_extra_enabled) {
    bootstrap_with_gc(est_media_risk, nboot = 5000, cores = 8)
  } else {
    NULL
  }, cue = tar_cue(depend = TRUE, command = FALSE)),
  
  tar_target(sum_bst_media_risk, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_media_risk)
  } else {
    NULL
  }, format = "rds"),
  
  tar_target(
    bst_fs_media_risk,
    if (bootstrap_enabled && bootstrap_extra_enabled) {
      bootstrap_with_gc(est_media_risk$first_stage_model,
                        nboot = 5000,
                        cores = 8)
    } else {
      NULL
    },
    cue = tar_cue(depend = TRUE, command = FALSE)
  ),
  
  tar_target(sum_bst_fs_media_risk, if (bootstrap_enabled && bootstrap_extra_enabled) {
    summary(bst_fs_media_risk)
  } else {
    NULL
  }, format = "rds"),
  
  ## H3: creates IRF data for regression analysis and IRF plots ----
  
  tar_target(
    data_with_trust_scores,
    fixed_other_complete_data %>% add_trust_scores(),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    data_with_trust_scores_and_c19_risk,
    data_with_trust_scores %>% add_c19_risk(),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  # depend = TRUE: rebuilt when improve_irf_models() changes, so the
  # stored value always matches the code (as find_best_control_normalized)
  # Public-data mode: needs AgeCurrent, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("find_best_control", c("AgeCurrent", "RuralUrban_RuralUrban")) else
  tar_target(
    find_best_control,
    data_with_trust_scores_and_c19_risk %>% improve_irf_models(),
    cue = tar_cue(depend = TRUE, command = TRUE)
  ),
  
  # depend = TRUE: rebuilt when improve_normalized_irf_models() changes,
  # because the supplementary table below is drawn from it
  # Public-data mode: needs AgeCurrent, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("find_best_control_normalized", c("AgeCurrent", "RuralUrban_RuralUrban")) else
  tar_target(
    find_best_control_normalized,
    data_with_trust_scores_and_c19_risk %>% improve_normalized_irf_models(),
    cue = tar_cue(depend = TRUE, command = TRUE)
  ),

  ## Supplementary table: control variables in the normalized IRF models ----
  # (R/08_supp_irf_controls.R; 30_methods.tex:86-91, moved to the supplement)
  # Public-data mode: needs AgeCurrent, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("supp_irf_controls_files", c("AgeCurrent", "RuralUrban_RuralUrban")) else
  tar_target(
    supp_irf_controls_files,
    write_supp_irf_controls(
      find_best_control_normalized$per_condition,
      tex_file = "tables/supp_irf_controls.tex",
      csv_file = "tables/supp_irf_controls.csv"
    ),
    format = "file"
  ),
  
  tar_target(
    irf_data_nocontrol,
    data_with_trust_scores_and_c19_risk %>% create_irf_data(),
    cue
    = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  # normalized low_x (0), mid_x (50), and high_x (100)
  tar_target(
    irf_data_nocontrol_normalized,
    data_with_trust_scores_and_c19_risk %>% create_normalized_irf_data(),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(export_shiny_data, {
    # create directory if it doesn't exist
    if (!dir.exists("cleaned_data")) {
      dir.create("cleaned_data")
    }
    filepath <- "cleaned_data/classified.csv"
    fixed_other_complete_data %>% export_classified_data(filepath)
    return(filepath)  # Explicitly return the file path
  }, format = "file"),
  
  tar_target(export_normalized_shiny_data, {
    # create directory if it doesn't exist
    if (!dir.exists("cleaned_data")) {
      dir.create("cleaned_data")
    }
    filepath <- "cleaned_data/classified_normalized.csv"
    fixed_other_complete_data %>% export_normalized_classified_data(filepath)
    return(filepath)  # Explicitly return the file path
  }, format = "file"),

  # Empirical group profiles for the Julia ABM: mean normalized IRF y-values
  # (x = 0, 50, 100) per social-influence group, pooled over contexts
  # (Household, Friends, Work, Country) and measures (Mask, Distancing).
  # Written twice: canonical copy next to the classified data, plus a
  # hand-off copy at the repo root (irf_profiles.csv) for the Julia side.
  tar_target(export_abm_group_profiles, {
    # create directory if it doesn't exist
    if (!dir.exists("cleaned_data")) {
      dir.create("cleaned_data")
    }
    profile_files <- c(
      "cleaned_data/abm_group_profiles.csv",
      "irf_profiles.csv"
    )
    export_abm_profiles(
      read_csv(export_normalized_shiny_data, show_col_types = FALSE),
      output_files = profile_files
    )
    return(profile_files)  # Explicitly return the file paths
  }, format = "file"),

  ## Public dataset of the data record (R/10_public_data.R) ----
  # Survey items, profiles and generalised demographics, in random row order. In
  # public-data mode the public dataset is the input; there the profiles
  # classified from its items are checked against its profile columns instead.
  if (!public_mode) tar_target(
    public_dataset_files,
    write_public_dataset(
      fixed_other_complete_data, export_shiny_data,
      data_file = "public_data/obbs_public.csv",
      codebook_file = "public_data/obbs_public_codebook.csv"
    ),
    format = "file"
  ) else tar_target(
    public_profiles_check,
    public_profile_check(export_shiny_data, public_data_file)
  ),
  
  tar_target(
    irf_plots_nocontrol,
    irf_data_nocontrol %>% create_irf_plots(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_data_control_trustscore,
    data_with_trust_scores_and_c19_risk %>% create_irf_data(model_func = "cubic", control = "trust_score"),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_plots_control_trustscore,
    irf_data_control_trustscore %>% create_irf_plots(
      control = c(name = "trust score", var = "trust_score"),
      export = TRUE
    ),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_data_control_c19risk,
    data_with_trust_scores_and_c19_risk %>% create_irf_data(model_func = "cubic", control = "c19_risk"),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_plots_control_c19risk,
    irf_data_control_c19risk %>% create_irf_plots(
      control = c(name = "COVID-19 risk", var = "c19_risk"),
      export = TRUE
    ),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  # versions with normalized data
  tar_target(
    irf_plots_nocontrol_normalized,
    irf_data_nocontrol_normalized %>% create_normalized_irf_plots(export = TRUE),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_data_control_trustscore_normalized,
    data_with_trust_scores_and_c19_risk %>% create_normalized_irf_data(model_func = "cubic", control = "trust_score"),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_plots_control_trustscore_normalized,
    irf_data_control_trustscore_normalized %>% create_normalized_irf_plots(
      control = c(name = "trust score", var = "trust_score"),
      export = TRUE
    ),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_data_control_c19risk_normalized,
    data_with_trust_scores_and_c19_risk %>% create_normalized_irf_data(model_func = "cubic", control = "c19_risk"),
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),
  
  tar_target(
    irf_plots_control_c19risk_normalized,
    irf_data_control_c19risk_normalized %>% create_normalized_irf_plots(
      control = c(name = "COVID-19 risk", var = "c19_risk"),
      export = TRUE
    ),
    format = "rds",
    cue = tar_cue(depend = FALSE, command = TRUE)
  ),

  ## H3: Methods figure, schematic of the nine IRF pattern classes ----
  # (R/irf_pattern_classes.R; 30_methods.tex:110)
  tar_target(
    irf_pattern_classes_files,
    write_irf_pattern_classes(
      png_file = "plots/irf_pattern_classes.png",
      pdf_file = "plots/irf_pattern_classes.pdf"
    ),
    format = "file"
  ),

  ## H3: Supplementary figure, profile shares across the thresholds 0-10 ----
  # (R/07_sensitivity_figure.R, ported from obbs-shiny; all 12 scenarios pooled)
  tar_target(
    sensitivity_figure_file,
    write_group_distribution_by_sensitivity(
      export_shiny_data,
      png_file = "plots/print/supp/group_distribution_by_sensitivity.png"
    ),
    format = "file"
  ),

  ## H3: Profile change within persons, threshold s2 (R/09_profile_stability.R) ----
  tar_target(
    profile_stability_file,
    write_profile_stability(export_shiny_data, csv_file = "tables/profile_stability.csv"),
    format = "file"
  ),


  # Generate reports ----
  
  ## Reports for descriptive statistics ----
  
  # Public-data mode: needs AgeCurrent, EducationGeneral, EducationVocational, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("report_descr_stats", c("AgeCurrent", "EducationGeneral", "EducationVocational", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_render(report_descr_stats, "reports/01_descr_stats.qmd", quiet = FALSE),
  
  ## Reports for SEM analysis ----
  
  # parameters for all variants
  tar_target(
    variant_params, variants
  ),
  
  # Render the Quarto report for each variant
  tar_quarto_rep(
    name = "sem_reports",
    # The name of the report target
    path = "reports/02_sem_analysis.qmd",
    # Path to the Quarto file
    execute_params = variants,  # Define the parameter in the Quarto file
    quiet = FALSE
  ),
  
  ## Correlation analysis report ----
  # Public-data mode: needs AgeCurrent, EducationGeneral, EducationVocational, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("report_corr_analysis", c("AgeCurrent", "EducationGeneral", "EducationVocational", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_render(report_corr_analysis, "reports/03_correlation_analysis.qmd", quiet = FALSE),
  
  ## Overall IRF report ----
  tar_render(report_irf_analysis, "reports/04_irf_analysis.qmd", quiet = FALSE),
  
  # parameters for all contexts
  tar_target(
    context_params, contexts,
  ),
  
  ## Reports for IRF analysis for each context ----
  # Public-data mode: needs AgeCurrent, LeftRight_LeftRight
  if (public_mode) public_mode_skip("irf_reports", c("AgeCurrent", "LeftRight_LeftRight")) else
  tar_quarto_rep(
    name = "irf_reports",
    # The name of the report target
    path = "reports/05_context_analysis.qmd",
    # Path to the Quarto file
    execute_params = contexts,    # Define the parameter in the Quarto file
    quiet = FALSE
  ),
  
  ## Midpoint analysis report ----
  # Public-data mode: needs AgeCurrent, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("report_midpoint_analysis", c("AgeCurrent", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_render(report_midpoint_analysis, "reports/06_midpoint_analysis.qmd", quiet = FALSE),
  
  ## Classifier ----
  # Public-data mode: needs AgeCurrent, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("report_classifier", c("AgeCurrent", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_render(report_classifier, "reports/07_train_group_classifier_report.qmd", quiet = FALSE),
  
  ## Group comparison report ----
  # Public-data mode: needs AgeCurrent, LeftRight_LeftRight, RuralUrban_RuralUrban
  if (public_mode) public_mode_skip("report_group_comparison", c("AgeCurrent", "LeftRight_LeftRight", "RuralUrban_RuralUrban")) else
  tar_render(report_group_comparison, "reports/08_group_comparison.qmd", quiet = FALSE)
)

list(data_prep, analysis)