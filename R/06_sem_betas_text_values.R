# Supplementary Table 3 (tab:betas) and the SEM numbers printed in the manuscript
# text and in Figure 2, from the cached bootstrap results. Referee 1, J R Soc Interface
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

# (a) Supplementary Table 3 ---------------------------------------------------

# Columns of tab:betas (manuscript name = model)
sem_betas_models <- c("Combined" = "aggregated", "Mask-wearing" = "mask",
                      "Distancing" = "distancing", "Vaccination" = "vaccination")

# The values of tab:betas, one row per cell: the six paths to MeasuresSelf
# (sem_predictors, R/05_sem_figure_table.R) with the original estimate, the
# 2.5 % and 97.5 % bootstrap bounds and the stars of the bootstrap p-value
# (sem_stars(), as in Figure 2 and the indicator table), then R2 and adjusted R2
# of MeasuresSelf (from the bootstrapped model object, as in
# write_sem_text_values()). `sum_bst` and `bst` are lists of
# summary(<boot_seminr_model>) and of bootstrap_model() results, named like the
# values of sem_betas_models.
sem_betas_values <- function(sum_bst, bst) {
  stopifnot(all(sem_betas_models %in% names(sum_bst)),
            all(sem_betas_models %in% names(bst)))
  rows <- lapply(names(sem_betas_models), function(mn) {
    m <- sem_betas_models[[mn]]
    paths <- dplyr::bind_rows(lapply(sem_predictors, function(p) {
      r <- sem_boot_row(sum_bst[[m]], p, "MeasuresSelf")
      tibble::tibble(row = p, row_label = sem_construct_labels[[p]], kind = "path",
                     estimate = r$estimate, ci_low = r$ci_low, ci_high = r$ci_high,
                     p = r$p_value, stars = r$stars)
    }))
    r2 <- tibble::tibble(
      row = c("R2", "AdjR2"), row_label = c("R2", "Adjusted R2"), kind = c("r2", "adj_r2"),
      estimate = unname(bst[[m]]$rSquared[c("Rsq", "AdjRsq"), "MeasuresSelf"]),
      ci_low = NA_real_, ci_high = NA_real_, p = NA_real_, stars = ""
    )
    dplyr::mutate(dplyr::bind_rows(paths, r2), model = m, model_label = mn, .before = 1)
  })
  dplyr::bind_rows(rows) |>
    dplyr::mutate(printed = dplyr::if_else(
      kind == "path",
      paste0(fmt_dec(estimate, 3), stars, " ", fmt_dec_ci(ci_low, ci_high, 3)),
      fmt_dec(estimate, 3)
    ))
}

# Writes the bare tabular of tab:betas (paths and R2 as rows, the four models as
# columns; three decimals, as in Figure 2) and its values as CSV (one row per
# cell). Arguments as sem_betas_values(). Returns both paths.
write_sem_betas_table <- function(sum_bst, bst, tex_file, csv_file) {
  v <- sem_betas_values(sum_bst, bst)
  cell <- function(m, rw) {
    r <- v[v$model == m & v$row == rw, ]
    stopifnot(nrow(r) == 1)
    if (r$kind == "path") {
      st <- if (r$stars == "") "" else paste0("^{", r$stars, "}")
      paste0("$", fmt_dec(r$estimate, 3), st, "\\ ", fmt_dec_ci(r$ci_low, r$ci_high, 3), "$")
    } else {
      paste0("$", fmt_dec(r$estimate, 3), "$")
    }
  }
  row_tex <- c(stats::setNames(sem_construct_labels[sem_predictors], sem_predictors),
               R2 = "$R^2$", AdjR2 = "Adjusted $R^2$")
  header <- paste(c("Predictor, $\\beta$ [95\\% CI]", names(sem_betas_models)), collapse = " & ")
  body <- unlist(lapply(names(row_tex), function(rw) {
    cells <- vapply(unname(sem_betas_models), function(m) cell(m, rw), character(1))
    c(paste0("    ", paste(c(row_tex[[rw]], cells), collapse = " & "), " \\\\"), "    \\hline")
  }))
  write_lines_lf(c(
    "% Written by the target sem_betas_table_file (R/06_sem_betas_text_values.R); do not edit.",
    "\\begin{tabular}{|l|c|c|c|c|}",
    "    \\hline",
    paste0("    ", header, " \\\\"),
    "    \\hline",
    body,
    # The comment sign keeps the line end from adding a space inside \resizebox
    "\\end{tabular}%"
  ), tex_file)
  dir.create(dirname(csv_file), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(v, csv_file, na = "")
  c(tex_file, csv_file)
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
    "40_results.tex:58", "First-stage beta Country, mask-wearing model (replaces the distancing sentence)",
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
