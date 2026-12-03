# Supplementary table: individual-level control variables in the normalized IRF
# models (30_methods.tex:86-91, moved to the supplement in the J R Soc Interface
# revision). For each of the 12 conditions (measure x reference group) and each
# control, improve_normalized_irf_models() (R/01_analysis.R) compares the AIC of
# the cubic mixed model with and without the control, both fitted on the same
# participants (AN-12b); the table gives, per
# control, the mean, minimum and maximum of the relative AIC improvement (%)
# across the 12 conditions. Used by the target supp_irf_controls_files.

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

# `per_condition`: the per_condition element of improve_normalized_irf_models()
# (target find_best_control_normalized), one row per condition and control with
# the relative improvement `aic_improvement` in %. Writes a bare booktabs tabular
# (caption in the manuscript) and a CSV, one row per control, sorted by the mean
# improvement; two decimals in the .tex (fmt_dec(), R/06_sem_betas_text_values.R).
# Returns both paths.
write_supp_irf_controls <- function(per_condition, tex_file, csv_file) {
  unknown <- setdiff(unique(per_condition$control), names(supp_irf_control_labels))
  if (length(unknown) > 0) {
    stop("write_supp_irf_controls: no label for ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  tab <- per_condition |>
    dplyr::group_by(control) |>
    dplyr::summarise(
      n_conditions = dplyr::n(),
      # participants in both fits (the same in every condition; checked below)
      n_participants = min(n_participants),
      n_participants_max = max(n_participants),
      # the same mean as improve_normalized_irf_models()$means
      mean_improvement = mean(aic_improvement, na.rm = TRUE),
      min_improvement = min(aic_improvement, na.rm = TRUE),
      max_improvement = max(aic_improvement, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(label = unname(supp_irf_control_labels[control])) |>
    dplyr::arrange(dplyr::desc(mean_improvement)) |>
    dplyr::select(control, label, n_conditions, n_participants, n_participants_max,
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

  for (f in c(tex_file, csv_file)) {
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  }
  readr::write_csv(tab, csv_file)

  tex_df <- tab |>
    dplyr::transmute(
      Control = label,
      Mean = fmt_dec(mean_improvement, 2),
      Min = fmt_dec(min_improvement, 2),
      Max = fmt_dec(max_improvement, 2)
    )
  tex <- kableExtra::kbl(
    tex_df, format = "latex", booktabs = TRUE, escape = TRUE,
    col.names = c("Control variable", "Mean", "Min.", "Max."),
    align = c("l", "r", "r", "r"),
    linesep = ""  # no extra space after every fifth row
  ) |>
    kableExtra::add_header_above(c(" " = 1, "Relative AIC improvement (%)" = 3))
  writeLines(as.character(tex), tex_file)

  c(tex_file, csv_file)
}
