# Supplementary table: individual-level control variables in the normalized IRF
# models (30_methods.tex:86-91, moved to the supplement in the J R Soc Interface
# revision). For each of the 12 conditions (measure x reference group) and each
# control, improve_normalized_irf_models() (R/01_analysis.R) compares the AIC of
# the cubic mixed model with and without the control, both fitted on the same
# participants (AN-12b). The table reports the AIC difference per control
# (AN-12c): Delta AIC = AIC without the control minus AIC with it (positive: the
# control improves the fit), its mean, minimum and maximum across the 12
# conditions and the number of conditions with Delta AIC > 10. Only AIC
# differences between models fitted to the same data are interpretable (Burnham &
# Anderson 2002, 2004); the relative improvement in % (AIC difference over |AIC|)
# stays in the CSV for reference. Used by the target supp_irf_controls_files.

# English labels of the 13 controls, in the order of improve_normalized_irf_models()
supp_irf_control_labels <- c(
  AgeCurrent            = "Age",
  is_female             = "Gender (female)",
  trust_score           = "Trust in institutions (mean score)",
  trust_gen             = "General trust in institutions",
  is_east_germany       = "East Germany",
  has_high_contact_job  = "High-contact job",
  is_rural              = "Rural residence",
  media_usage_new       = "New-media use",
  media_usage_trad      = "Traditional-media use",
  c19_risk              = "COVID-19 risk perception",
  CostsSelf_Mask        = "Costs of mask-wearing",
  CostsSelf_Distancing  = "Costs of distancing",
  CostsSelf_Vaccination = "Costs of vaccination"
)

# Delta AIC above this counts as substantial support for the model with the control
supp_irf_delta_aic_threshold <- 10

# `per_condition`: the per_condition element of improve_normalized_irf_models()
# (target find_best_control_normalized), one row per condition and control with
# aic_no_control, aic_with_control, the relative improvement `aic_improvement`
# in % and n_participants. Writes a bare booktabs tabular (caption in the
# manuscript; Delta AIC with one decimal via fmt_dec(), R/06_sem_betas_text_values.R)
# and a CSV, one row per control, sorted by the mean Delta AIC, largest first.
# Returns both paths.
write_supp_irf_controls <- function(per_condition, tex_file, csv_file) {
  unknown <- setdiff(unique(per_condition$control), names(supp_irf_control_labels))
  if (length(unknown) > 0) {
    stop("write_supp_irf_controls: no label for ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  tab <- per_condition |>
    dplyr::mutate(delta_aic = aic_no_control - aic_with_control) |>
    dplyr::group_by(control) |>
    dplyr::summarise(
      n_conditions = dplyr::n(),
      # participants in both fits (the same in every condition; checked below)
      n_participants = min(n_participants),
      n_participants_max = max(n_participants),
      mean_delta_aic = mean(delta_aic),
      min_delta_aic = min(delta_aic),
      max_delta_aic = max(delta_aic),
      n_conditions_delta_aic_above_10 = sum(delta_aic > supp_irf_delta_aic_threshold),
      # relative improvement in %, as before (the same mean as
      # improve_normalized_irf_models()$means)
      mean_improvement = mean(aic_improvement, na.rm = TRUE),
      min_improvement = min(aic_improvement, na.rm = TRUE),
      max_improvement = max(aic_improvement, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(label = unname(supp_irf_control_labels[control])) |>
    dplyr::arrange(dplyr::desc(mean_delta_aic)) |>
    dplyr::select(control, label, n_conditions, n_participants, n_participants_max,
                  mean_delta_aic, min_delta_aic, max_delta_aic, n_conditions_delta_aic_above_10,
                  mean_improvement, min_improvement, max_improvement)
  if (any(tab$n_conditions != 12)) {
    stop("write_supp_irf_controls: expected 12 conditions per control", call. = FALSE)
  }
  if (any(tab$n_participants != tab$n_participants_max)) {
    stop("write_supp_irf_controls: participants differ between conditions for ",
         paste(tab$control[tab$n_participants != tab$n_participants_max], collapse = ", "),
         call. = FALSE)
  }
  tab <- dplyr::select(tab, -n_participants_max)
  # The .tex is written unescaped (for the math in the header): labels must be plain text
  if (any(grepl("[%&_#$^{}~\\\\]", tab$label))) {
    stop("write_supp_irf_controls: a label contains a LaTeX special character", call. = FALSE)
  }

  for (f in c(tex_file, csv_file)) {
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  }
  readr::write_csv(tab, csv_file)

  # Negative Delta AIC with a minus sign, "$-$1.9" (latex_minus(), R/05_sem_figure_table.R;
  # AN-13); the CSV above keeps plain numbers
  tex_df <- tab |>
    dplyr::transmute(
      Control = label,
      Mean = latex_minus(fmt_dec(mean_delta_aic, 1)),
      Min = latex_minus(fmt_dec(min_delta_aic, 1)),
      Max = latex_minus(fmt_dec(max_delta_aic, 1)),
      Above = as.character(n_conditions_delta_aic_above_10)
    )
  tex <- kableExtra::kbl(
    tex_df, format = "latex", booktabs = TRUE, escape = FALSE,
    col.names = c("Control variable", "Mean", "Min.", "Max.",
                  paste0("Conditions with $\\Delta$AIC $>$ ", supp_irf_delta_aic_threshold)),
    align = c("l", "r", "r", "r", "r"),
    linesep = ""  # no extra space after every fifth row
  ) |>
    kableExtra::add_header_above(
      # Short spanner (AN-14): a wider one stretches the last of its columns; the
      # caption defines Delta AIC (without minus with the control)
      c(" " = 1, "$\\\\Delta$AIC" = 3, " " = 1),
      escape = FALSE
    )
  writeLines(as.character(tex), tex_file)

  c(tex_file, csv_file)
}
