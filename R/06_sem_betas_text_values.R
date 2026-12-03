# Table 1 (tab:betas) and the SEM numbers printed in the manuscript text and in
# Figure 2, from the cached bootstrap results. Referee 1, J R Soc Interface
# revision: every number comes from a target, none is typed by hand.
# Used by the targets sem_betas_table_file and sem_text_values_file, which are
# guarded by bootstrap_enabled. Helpers (sem_construct_labels, sem_predictors,
# sem_first_order, tidy_seminr_boot, fmt_fig, fmt_loading) are defined in
# R/05_sem_figure_table.R.

# Fixed decimals as printed; a value that rounds to zero loses its minus sign
fmt_dec <- function(x, digits) {
  s <- formatC(x, format = "f", digits = digits)
  zero <- grepl("^-0\\.?0*$", s)
  s[zero] <- sub("^-", "", s[zero])
  s
}
fmt_dec_ci <- function(lo, hi, digits) {
  paste0("[", fmt_dec(lo, digits), ", ", fmt_dec(hi, digits), "]")
}

# The one row from -> to of a bootstrapped matrix of summary(<boot_seminr_model>)
sem_boot_row <- function(bst_summary, from, to, what = "bootstrapped_paths") {
  r <- tidy_seminr_boot(bst_summary[[what]])
  r <- r[r$from == from & r$to == to, ]
  if (nrow(r) != 1) {
    stop("sem_boot_row: no unique row ", from, " -> ", to, " in ", what, call. = FALSE)
  }
  r
}

# Writes `lines` with LF line ends on every platform. (The manuscript .tex files
# use CRLF; LaTeX reads both.)
write_lines_lf <- function(lines, file) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = "\n")
}

# (a) Table 1 -----------------------------------------------------------------

# Rows (manuscript name = model) and columns of tab:betas, 40_results.tex:33-45
sem_betas_rows <- c("Combined" = "aggregated", "Mask-wearing" = "mask",
                    "Distancing" = "distancing", "Vaccination" = "vaccination")
sem_betas_cols <- c("SocialInfluence", "Attitude", "TrustInInstitutions")

# Writes the bare tabular of tab:betas in the manuscript's layout: original
# estimate and the 2.5 % and 97.5 % bootstrap bounds of each path to
# MeasuresSelf, two decimals. `sum_bst` is a list of summary(<boot_seminr_model>)
# named like the values of sem_betas_rows. Returns the file path.
write_sem_betas_table <- function(sum_bst, tex_file) {
  stopifnot(all(sem_betas_rows %in% names(sum_bst)))
  cell <- function(model, construct) {
    r <- sem_boot_row(sum_bst[[model]], construct, "MeasuresSelf")
    paste0("$", fmt_dec(r$estimate, 2), "\\ ", fmt_dec_ci(r$ci_low, r$ci_high, 2), "$")
  }
  header <- paste(c("Model", paste(sem_construct_labels[sem_betas_cols], "$\\beta$ [95\\% CI]")),
                  collapse = " & ")
  body <- unlist(lapply(names(sem_betas_rows), function(rn) {
    cells <- vapply(sem_betas_cols, function(cn) cell(sem_betas_rows[[rn]], cn), character(1))
    c(paste0("    ", paste(c(rn, cells), collapse = " & "), " \\\\"), "    \\hline")
  }))
  write_lines_lf(c(
    "% Written by the target sem_betas_table_file (R/06_sem_betas_text_values.R); do not edit.",
    "\\begin{tabular}{|l|c|c|c|}",
    "    \\hline",
    paste0("    ", header, " \\\\"),
    "    \\hline",
    body,
    # The comment sign keeps the line end from adding a space inside \resizebox
    "\\end{tabular}%"
  ), tex_file)
  tex_file
}

# (b) SEM numbers in the text and in Figure 2 ---------------------------------

# One row per SEM number printed in the manuscript text or in Figure 2.
# location: file:line in the manuscript; model: key of the lists passed to
# write_sem_text_values(); stage: "second" (the two-stage model as reported)
# or "first" (its first-stage model); kind: path, weight, loading, r2 (plain
# R2, as Figure 2 prints it), adj_r2 (adjusted R2: the explained variance in the
# text) or ratio (beta of `from` over beta of `to`, both paths to MeasuresSelf);
# format: how `printed` is formed (see sem_text_value_printed()).
sem_text_value_spec <- function() {
  lab <- sem_construct_labels
  fig <- "40_results.tex:25 (Figure 2)"
  figure <- dplyr::bind_rows(
    tibble::tibble(
      location = fig,
      quantity = paste0("Figure 2: path ", lab[sem_predictors], " -> ", lab[["MeasuresSelf"]]),
      model = "aggregated", stage = "second", kind = "path",
      from = sem_predictors, to = "MeasuresSelf", format = "fig_path"
    ),
    tibble::tibble(
      location = fig, quantity = paste0("Figure 2: R2 of ", lab[["MeasuresSelf"]]),
      model = "aggregated", stage = "second", kind = "r2",
      from = NA_character_, to = "MeasuresSelf", format = "fig_r2"
    ),
    tibble::tibble(
      location = fig,
      quantity = paste0("Figure 2: weight of ", lab[sem_first_order], " on ", lab[["SocialInfluence"]]),
      model = "aggregated", stage = "second", kind = "weight",
      from = sem_first_order, to = "SocialInfluence", format = "fig_weight"
    ),
    tibble::tibble(
      location = fig, quantity = "Figure 2: loading (lambda) of the single item of Risk Perception",
      model = "aggregated", stage = "second", kind = "loading",
      from = NA_character_, to = "RiskPerception", format = "fig_loading"
    )
  )
  text <- tibble::tribble(
    ~location, ~quantity, ~model, ~stage, ~kind, ~from, ~to, ~format,
    "40_results.tex:13", "Explained variance (adjusted R2), combined model",
      "aggregated", "second", "adj_r2", NA, "MeasuresSelf", "pct",
    "40_results.tex:15", "beta Social Influence, combined model",
      "aggregated", "second", "path", "SocialInfluence", "MeasuresSelf", "beta2",
    "40_results.tex:15", "beta Attitude, combined model",
      "aggregated", "second", "path", "Attitude", "MeasuresSelf", "beta2",
    "40_results.tex:15", "beta Trust in Institutions, combined model",
      "aggregated", "second", "path", "TrustInInstitutions", "MeasuresSelf", "beta2",
    "40_results.tex:15", "Ratio of the Social Influence and Attitude betas (text: roughly twice)",
      "aggregated", "second", "ratio", "SocialInfluence", "Attitude", "ratio1",
    "40_results.tex:15", "Ratio of the Social Influence and Trust in Institutions betas (text: almost five times)",
      "aggregated", "second", "ratio", "SocialInfluence", "TrustInInstitutions", "ratio1",
    "40_results.tex:17", "beta Costs of Behaviour, combined model (text: beta < 0.1)",
      "aggregated", "second", "path", "CostsSelf", "MeasuresSelf", "lt01",
    "40_results.tex:17", "beta Media Frequency, combined model (text: beta < 0.1)",
      "aggregated", "second", "path", "MediaFrequency", "MeasuresSelf", "lt01",
    "40_results.tex:17", "beta Risk Perception, combined model (text: beta < 0.1)",
      "aggregated", "second", "path", "RiskPerception", "MeasuresSelf", "lt01",
    "40_results.tex:18", "First-stage beta Household, combined model",
      "aggregated", "first", "path", "MeasuresHousehold", "MeasuresSelf", "beta2_ci",
    "40_results.tex:18", "First-stage beta Friends, combined model",
      "aggregated", "first", "path", "MeasuresFriends", "MeasuresSelf", "beta2_ci",
    "40_results.tex:18", "First-stage beta Coworkers, combined model",
      "aggregated", "first", "path", "MeasuresWork", "MeasuresSelf", "beta2_ci",
    "40_results.tex:19", "First-stage beta Country, combined model (not significant)",
      "aggregated", "first", "path", "MeasuresCountry", "MeasuresSelf", "beta2_ci",
    "40_results.tex:53", "beta Trust in Institutions, vaccination model",
      "vaccination", "second", "path", "TrustInInstitutions", "MeasuresSelf", "beta2",
    "40_results.tex:53", "beta Trust in Institutions, mask-wearing model",
      "mask", "second", "path", "TrustInInstitutions", "MeasuresSelf", "beta2",
    "40_results.tex:53", "beta Trust in Institutions, distancing model",
      "distancing", "second", "path", "TrustInInstitutions", "MeasuresSelf", "beta2",
    "40_results.tex:56", "Explained variance (adjusted R2), mask-wearing model",
      "mask", "second", "adj_r2", NA, "MeasuresSelf", "pct",
    "40_results.tex:56", "Explained variance (adjusted R2), distancing model",
      "distancing", "second", "adj_r2", NA, "MeasuresSelf", "pct",
    "40_results.tex:56", "Explained variance (adjusted R2), vaccination model",
      "vaccination", "second", "adj_r2", NA, "MeasuresSelf", "pct",
    "40_results.tex:57", "First-stage beta Household, mask-wearing model",
      "mask", "first", "path", "MeasuresHousehold", "MeasuresSelf", "beta2",
    "40_results.tex:58 (IF-3)", "First-stage beta Country, mask-wearing model (replaces the distancing sentence)",
      "mask", "first", "path", "MeasuresCountry", "MeasuresSelf", "beta2_ci",
    "40_results.tex:60", "beta Media Frequency, vaccination model",
      "vaccination", "second", "path", "MediaFrequency", "MeasuresSelf", "beta2",
    "50_discussion.tex:7", "Explained variance (adjusted R2), combined model",
      "aggregated", "second", "adj_r2", NA, "MeasuresSelf", "pct",
    "50_discussion.tex:114", "beta Costs of Behaviour, combined model (text: beta < 0.1)",
      "aggregated", "second", "path", "CostsSelf", "MeasuresSelf", "lt01",
    "50_discussion.tex:114", "beta Media Frequency, combined model (text: beta < 0.1)",
      "aggregated", "second", "path", "MediaFrequency", "MeasuresSelf", "lt01",
    "PRE_abstract.tex:10", "Explained variance (adjusted R2), combined model",
      "aggregated", "second", "adj_r2", NA, "MeasuresSelf", "pct"
  )
  dplyr::bind_rows(figure, text)
}

# The string as printed. Figure 2 rows use the figure's own formatting
# (three decimals, typographic minus, stars); text rows use the manuscript's
# precision (two decimals, the explained variance in whole per cent).
sem_text_value_printed <- function(format, estimate, ci_low, ci_high, stars) {
  switch(format,
    fig_path = paste0(fmt_fig(estimate), stars, " [", fmt_fig(ci_low), ", ", fmt_fig(ci_high), "]"),
    fig_weight = paste0(fmt_fig(estimate), stars),
    fig_r2 = fmt_fig(estimate),
    fig_loading = fmt_loading(estimate),
    beta2 = fmt_dec(estimate, 2),
    beta2_ci = paste(fmt_dec(estimate, 2), fmt_dec_ci(ci_low, ci_high, 2)),
    pct = paste0(fmt_dec(100 * estimate, 0), " %"),
    lt01 = if (abs(estimate) < 0.1) "< 0.1" else fmt_dec(estimate, 2),
    ratio1 = fmt_dec(estimate, 1),
    stop("sem_text_value_printed: unknown format ", format, call. = FALSE)
  )
}

# Writes tables/sem_text_values.csv: one row per SEM number in the text and in
# Figure 2. `bst`, `sum_bst` and `sum_bst_fs` are lists of bootstrap_model()
# results, their summaries and the summaries of the first-stage bootstraps,
# named by model (aggregated, mask, distancing, vaccination). R2 and adjusted R2
# are taken from the bootstrapped model object (the original estimate). Returns
# the file path.
write_sem_text_values <- function(bst, sum_bst, sum_bst_fs, csv_file) {
  spec <- sem_text_value_spec()
  rows <- lapply(seq_len(nrow(spec)), function(i) {
    s <- spec[i, ]
    smry <- if (s$stage == "first") sum_bst_fs[[s$model]] else sum_bst[[s$model]]
    if (is.null(smry)) {
      stop("write_sem_text_values: no summary for ", s$model, " (", s$stage, " stage)", call. = FALSE)
    }
    v <- switch(s$kind,
      path = {
        r <- sem_boot_row(smry, s$from, s$to)
        list(path = paste(s$from, "->", s$to), r = r)
      },
      weight = {
        r <- sem_boot_row(smry, s$from, s$to, "bootstrapped_weights")
        list(path = paste(s$from, "->", s$to, "(weight)"), r = r)
      },
      loading = {
        r <- tidy_seminr_boot(smry$bootstrapped_loadings)
        r <- r[r$to == s$to, ]
        stopifnot(nrow(r) == 1)
        list(path = paste(r$from, "->", r$to, "(loading)"), r = r)
      },
      r2 = {
        est <- bst[[s$model]]$rSquared["Rsq", s$to]
        list(path = paste("R2", s$to),
             r = tibble::tibble(estimate = est, ci_low = NA_real_, ci_high = NA_real_,
                                p_value = NA_real_, stars = ""))
      },
      adj_r2 = {
        est <- bst[[s$model]]$rSquared["AdjRsq", s$to]
        list(path = paste("Adjusted R2", s$to),
             r = tibble::tibble(estimate = est, ci_low = NA_real_, ci_high = NA_real_,
                                p_value = NA_real_, stars = ""))
      },
      ratio = {
        a <- sem_boot_row(smry, s$from, "MeasuresSelf")
        b <- sem_boot_row(smry, s$to, "MeasuresSelf")
        list(path = paste0(s$from, " -> MeasuresSelf / ", s$to, " -> MeasuresSelf"),
             r = tibble::tibble(estimate = a$estimate / b$estimate, ci_low = NA_real_,
                                ci_high = NA_real_, p_value = NA_real_, stars = ""))
      },
      stop("write_sem_text_values: unknown kind ", s$kind, call. = FALSE)
    )
    tibble::tibble(
      location = s$location,
      quantity = s$quantity,
      model = if (s$stage == "first") paste(s$model, "(first stage)") else s$model,
      path = v$path,
      estimate = v$r$estimate,
      ci_low = v$r$ci_low,
      ci_high = v$r$ci_high,
      p = v$r$p_value,
      printed = sem_text_value_printed(s$format, v$r$estimate, v$r$ci_low, v$r$ci_high, v$r$stars)
    )
  })
  out <- dplyr::bind_rows(rows)
  dir.create(dirname(csv_file), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(out, csv_file, na = "")
  csv_file
}
