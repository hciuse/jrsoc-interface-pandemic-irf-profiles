# Figure 2 (construct level) and supplementary indicator-weight table for the
# combined (aggregated) PLS-SEM model. Referee 1, J R Soc Interface revision:
# the seminr plot with all indicator boxes was hard to read, so the figure keeps
# the construct level only and the indicator level moves to a table.
#
# Both writers take seminr bootstrap results (bootstrap_model() and its
# summary()) and are called from targets guarded by bootstrap_enabled.
# Significance follows seminr's own plot: stars from the "Bootstrap P Val"
# column of summary(), * p < .05, ** p < .01, *** p < .001.

# Construct names as the manuscript uses them (30_methods.tex, 40_results.tex)
sem_construct_labels <- c(
  SocialInfluence = "Social Influence",
  Attitude = "Attitude",
  TrustInInstitutions = "Trust in Institutions",
  RiskPerception = "Risk Perception",
  MediaFrequency = "Media Frequency",
  CostsSelf = "Costs of Behaviour",
  MeasuresSelf = "Protective Behaviour Intention",
  MeasuresHousehold = "Household",
  MeasuresFriends = "Friends",
  MeasuresWork = "Coworkers",
  MeasuresCountry = "Country"
)

# Display order: predictors of MeasuresSelf top to bottom, first-order
# constructs of SocialInfluence top to bottom
sem_predictors <- c("SocialInfluence", "Attitude", "TrustInInstitutions",
                    "RiskPerception", "MediaFrequency", "CostsSelf")
sem_first_order <- c("MeasuresHousehold", "MeasuresFriends", "MeasuresWork",
                     "MeasuresCountry")

sem_stars <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

# One bootstrapped matrix of summary(<boot_seminr_model>) as a tibble.
# Rows are named "<from>  ->  <to>".
tidy_seminr_boot <- function(boot_matrix) {
  parts <- strsplit(rownames(boot_matrix), "\\s+->\\s+")
  tibble::tibble(
    from = vapply(parts, `[`, character(1), 1),
    to = vapply(parts, `[`, character(1), 2),
    estimate = unname(boot_matrix[, "Original Est."]),
    boot_mean = unname(boot_matrix[, "Bootstrap Mean"]),
    boot_sd = unname(boot_matrix[, "Bootstrap SD"]),
    t_stat = unname(boot_matrix[, "T Stat."]),
    ci_low = unname(boot_matrix[, "2.5% CI"]),
    ci_high = unname(boot_matrix[, "97.5% CI"]),
    p_value = unname(boot_matrix[, "Bootstrap P Val"])
  ) |>
    # A fixed parameter (single-item loading of 1) has no sampling variance:
    # no t, p or significance
    dplyr::mutate(
      fixed = boot_sd < 1e-8,
      p_value = dplyr::if_else(fixed, NA_real_, p_value),
      stars = sem_stars(p_value)
    )
}

fmt3 <- function(x) formatC(x, format = "f", digits = 3)
fmt_ci <- function(lo, hi) paste0("[", fmt3(lo), ", ", fmt3(hi), "]")

# (a) Figure 2 ---------------------------------------------------------------

# Writes the construct-level path figure as PNG (600 dpi) and PDF and returns
# both paths. Size: 17 cm wide (text width of rsproca_new.cls is 170 mm).
write_sem_path_figure <- function(bst_model, bst_summary, png_file, pdf_file,
                                  width_cm = 17, height_cm = 11) {
  paths <- tidy_seminr_boot(bst_summary$bootstrapped_paths) |>
    dplyr::filter(to == "MeasuresSelf", from %in% sem_predictors)
  hoc_weights <- tidy_seminr_boot(bst_summary$bootstrapped_weights) |>
    dplyr::filter(to == "SocialInfluence", from %in% sem_first_order)
  stopifnot(nrow(paths) == length(sem_predictors),
            nrow(hoc_weights) == length(sem_first_order))
  r2 <- bst_model$rSquared["Rsq", "MeasuresSelf"]

  # Layout in cm on a width_cm x height_cm canvas
  box_h <- 0.9
  pred_x <- 7.0; pred_w <- 3.9
  fo_x <- 1.35; fo_w <- 2.3; fo_h <- 0.75
  out_x <- 14.6; out_w <- 4.2; out_h <- 4.6
  pred_y <- seq(8.6, 1.0, length.out = length(sem_predictors))
  out_y <- mean(pred_y)
  fo_y <- pred_y[1] + c(1.5, 0.5, -0.5, -1.5) * 1.0
  # Figure-only number format with a typographic minus sign
  fmt_fig <- function(x) sub("-", "\u2212", fmt3(x), fixed = TRUE)

  boxes <- dplyr::bind_rows(
    tibble::tibble(construct = sem_predictors, x = pred_x, y = pred_y,
                   w = pred_w, h = box_h, size_pt = 9, face = "plain"),
    tibble::tibble(construct = sem_first_order, x = fo_x, y = fo_y,
                   w = fo_w, h = fo_h, size_pt = 8.5, face = "plain")
  ) |>
    dplyr::mutate(label = unname(sem_construct_labels[construct]),
                  size_mm = size_pt / ggplot2::.pt)  # geom_text sizes are in mm

  # Structural paths: predictor right edge -> fanned points on the outcome's left edge
  path_df <- paths |>
    dplyr::mutate(
      y_from = pred_y[match(from, sem_predictors)],
      x_from = pred_x + pred_w / 2,
      x_to = out_x - out_w / 2,
      y_to = out_y + (seq(1.9, -1.9, length.out = length(sem_predictors)))[match(from, sem_predictors)],
      significant = stars != "",
      t_lab = 0.45,
      x_lab = x_from + t_lab * (x_to - x_from),
      y_lab = y_from + t_lab * (y_to - y_from),
      label = paste0("\u03b2 = ", fmt_fig(estimate), stars, "\n[", fmt_fig(ci_low), ", ", fmt_fig(ci_high), "]")
    )

  # Outer weights of the first-order constructs on SocialInfluence
  w_df <- hoc_weights |>
    dplyr::mutate(
      y_from = fo_y[match(from, sem_first_order)],
      x_from = fo_x + fo_w / 2,
      x_to = pred_x - pred_w / 2,
      y_to = pred_y[1] + (c(0.3, 0.1, -0.1, -0.3))[match(from, sem_first_order)],
      significant = stars != "",
      x_lab = x_from + 0.4 * (x_to - x_from),
      y_lab = y_from + 0.4 * (y_to - y_from),
      label = paste0("w = ", fmt_fig(estimate), stars)
    )

  col_sig <- "grey10"; col_ns <- "grey55"
  arrow_spec <- grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")
  pt <- function(x) x / ggplot2::.pt

  p <- ggplot2::ggplot() +
    # arrows first, boxes on top
    ggplot2::geom_segment(
      data = path_df,
      ggplot2::aes(x = x_from, y = y_from, xend = x_to, yend = y_to,
                   colour = significant, linetype = significant),
      linewidth = 0.45, arrow = arrow_spec
    ) +
    ggplot2::geom_segment(
      data = w_df,
      ggplot2::aes(x = x_from, y = y_from, xend = x_to, yend = y_to,
                   colour = significant, linetype = significant),
      linewidth = 0.4, arrow = arrow_spec
    ) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = col_sig, `FALSE` = col_ns), guide = "none") +
    ggplot2::scale_linetype_manual(values = c(`TRUE` = "solid", `FALSE` = "22"), guide = "none") +
    ggplot2::geom_rect(
      data = boxes,
      ggplot2::aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2),
      fill = "grey95", colour = "grey20", linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = boxes, ggplot2::aes(x = x, y = y, label = label, size = size_mm),
      colour = "black", lineheight = 0.9
    ) +
    # outcome box with R^2
    ggplot2::annotate("rect", xmin = out_x - out_w / 2, xmax = out_x + out_w / 2,
                      ymin = out_y - out_h / 2, ymax = out_y + out_h / 2,
                      fill = "grey85", colour = "grey10", linewidth = 0.5) +
    ggplot2::annotate("text", x = out_x, y = out_y + 0.3,
                      label = "Protective Behaviour\nIntention",
                      size = pt(9.5), fontface = "bold", lineheight = 0.9) +
    ggplot2::annotate("text", x = out_x, y = out_y - 0.6,
                      label = paste0("R\u00b2 = ", fmt_fig(r2)), size = pt(9)) +
    # path and weight labels on a white background
    ggplot2::geom_label(
      data = path_df,
      ggplot2::aes(x = x_lab, y = y_lab, label = label, colour = significant),
      size = pt(8), lineheight = 0.9, fill = "white",
      linewidth = 0, label.padding = grid::unit(0.6, "mm")
    ) +
    ggplot2::geom_label(
      data = w_df,
      ggplot2::aes(x = x_lab, y = y_lab, label = label, colour = significant),
      size = pt(7.5), fill = "white",
      linewidth = 0, label.padding = grid::unit(0.4, "mm")
    ) +
    # column headers
    ggplot2::annotate("text", x = fo_x - fo_w / 2, y = max(fo_y) + fo_h / 2 + 0.3,
                      label = "Perceived behaviour of", size = pt(8), fontface = "italic",
                      hjust = 0) +
    ggplot2::scale_size_identity() +
    ggplot2::scale_x_continuous(limits = c(0, width_cm), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, height_cm), expand = c(0, 0)) +
    ggplot2::coord_fixed(ratio = 1, clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))

  for (f in c(png_file, pdf_file)) {
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  }
  ggplot2::ggsave(png_file, p, width = width_cm, height = height_cm, units = "cm",
                  dpi = 600, device = ragg::agg_png, bg = "white")
  ggplot2::ggsave(pdf_file, p, width = width_cm, height = height_cm, units = "cm",
                  device = grDevices::cairo_pdf, bg = "white")
  c(png_file, pdf_file)
}

# (b) Supplementary indicator table ------------------------------------------

# One row per indicator: outer weight with bootstrap 95 % CI and significance.
# Indicators of the first-order constructs of SocialInfluence come from the
# bootstrapped first stage, all others from the bootstrapped (second-stage)
# model. The single-item RiskPerception gets its loading (fixed at 1).
# `labels` has columns construct, variable, label (tables/sem_indicator_labels.csv).
# Writes a booktabs .tex (tabular only, caption in the manuscript) and a CSV;
# returns both paths.
write_sem_indicator_table <- function(bst_summary, bst_fs_summary, labels,
                                      tex_file, csv_file) {
  single_item <- "RiskPerception"
  construct_order <- c(sem_first_order, "Attitude", "TrustInInstitutions",
                       single_item, "MediaFrequency", "CostsSelf", "MeasuresSelf")

  second_stage <- tidy_seminr_boot(bst_summary$bootstrapped_weights) |>
    dplyr::filter(to %in% setdiff(construct_order, c(sem_first_order, single_item))) |>
    dplyr::mutate(stage = "second stage", estimate_type = "weight")
  first_stage <- tidy_seminr_boot(bst_fs_summary$bootstrapped_weights) |>
    dplyr::filter(to %in% sem_first_order) |>
    dplyr::mutate(stage = "first stage", estimate_type = "weight")
  loading <- tidy_seminr_boot(bst_summary$bootstrapped_loadings) |>
    dplyr::filter(to == single_item) |>
    dplyr::mutate(stage = "second stage", estimate_type = "loading")

  est <- dplyr::bind_rows(second_stage, first_stage, loading) |>
    dplyr::rename(variable = from, construct = to)

  # Every model indicator needs a label and every label an estimate
  missing_labels <- setdiff(est$variable, labels$variable)
  missing_est <- setdiff(labels$variable, est$variable)
  if (length(missing_labels) > 0 || length(missing_est) > 0) {
    stop("write_sem_indicator_table: label mapping and model do not match. ",
         "Without label: ", paste(missing_labels, collapse = ", "),
         "; without estimate: ", paste(missing_est, collapse = ", "))
  }
  mismatch <- est |>
    dplyr::inner_join(labels, by = "variable", suffix = c("", "_lab")) |>
    dplyr::filter(construct != construct_lab)
  if (nrow(mismatch) > 0) {
    stop("write_sem_indicator_table: construct in label mapping differs for ",
         paste(mismatch$variable, collapse = ", "))
  }

  tab <- est |>
    dplyr::left_join(dplyr::select(labels, variable, label), by = "variable") |>
    dplyr::mutate(
      construct_label = unname(sem_construct_labels[construct]),
      # Group headers say whose behaviour the short behaviour labels refer to
      group = dplyr::case_when(
        construct %in% sem_first_order ~
          paste0("Social Influence: ", construct_label, " (perceived willingness)"),
        construct == "MeasuresSelf" ~ paste0(construct_label, " (own willingness)"),
        construct == "CostsSelf" ~ paste0(construct_label, " (own costs)"),
        TRUE ~ construct_label
      ),
      construct = factor(construct, levels = construct_order),
      label_order = match(variable, labels$variable)
    ) |>
    dplyr::arrange(construct, label_order) |>
    dplyr::mutate(construct = as.character(construct)) |>
    dplyr::select(construct, construct_label, group, variable, label,
                  estimate_type, stage, estimate, boot_mean, boot_sd, t_stat,
                  ci_low, ci_high, p_value, significance = stars)

  for (f in c(tex_file, csv_file)) {
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  }
  readr::write_csv(dplyr::select(tab, -group), csv_file)

  tex_df <- tab |>
    dplyr::transmute(
      Indicator = label,
      Variable = variable,
      Estimate = paste0(fmt3(estimate), dplyr::if_else(estimate_type == "loading", " (loading)", "")),
      CI = dplyr::if_else(is.na(p_value), "--", fmt_ci(ci_low, ci_high)),
      Sig = dplyr::case_when(is.na(p_value) ~ "--", significance == "" ~ "n.s.", TRUE ~ significance)
    )
  group_index <- rle(tab$group)
  tex <- kableExtra::kbl(
    tex_df, format = "latex", booktabs = TRUE, escape = TRUE,
    col.names = c("Indicator", "Variable", "Weight", "95% CI", "Sig."),
    align = c("l", "l", "r", "c", "l")
  ) |>
    kableExtra::column_spec(1, width = "4.2cm") |>
    kableExtra::pack_rows(index = stats::setNames(group_index$lengths, group_index$values),
                        latex_gap_space = "0.15em")
  writeLines(as.character(tex), tex_file)

  c(tex_file, csv_file)
}
