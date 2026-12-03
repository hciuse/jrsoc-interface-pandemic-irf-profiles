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

# Minus signs for the LaTeX tables (AN-13): a hyphen that starts a number (not
# after a letter or digit, followed by a digit) becomes "$-$", e.g. "-1.9" ->
# "$-$1.9", "[-0.055, 0.017]" -> "[$-$0.055, 0.017]". Only for .tex output;
# CSV files and the text values keep plain hyphens.
latex_minus_pattern <- "(?<![[:alnum:]])-(?=[0-9])"
latex_minus <- function(x) gsub(latex_minus_pattern, "$-$", x, perl = TRUE)

# (a) Figure 2 ---------------------------------------------------------------

# Construct shapes follow seminr's plot convention and are derived from the
# model definition: composites (mode A or B, including the higher-order
# composite) are hexagons, reflective constructs are ellipses, and the
# first-order constructs of the higher-order construct, which enter the second
# stage as construct scores, are rectangles.
sem_construct_shape <- function(bst_model, constructs) {
  mm <- unique(as.data.frame(bst_model$mmMatrix)[, c("construct", "type")])
  type <- mm$type[match(constructs, mm$construct)]
  dplyr::case_when(
    !(constructs %in% bst_model$constructs) ~ "rectangle",
    type == "C" ~ "ellipse",
    type %in% c("A", "B", "HOCA", "HOCB") ~ "hexagon",
    TRUE ~ NA_character_
  )
}

# Outline of one node as polygon points (hexagon with pointed left and right
# ends, ellipse, or rectangle; w and h are the full width and height)
sem_shape_outline <- function(id, shape, x, y, w, h, inset) {
  if (shape == "hexagon") {
    px <- c(x - w / 2, x - w / 2 + inset, x + w / 2 - inset, x + w / 2,
            x + w / 2 - inset, x - w / 2 + inset)
    py <- c(y, y + h / 2, y + h / 2, y, y - h / 2, y - h / 2)
  } else if (shape == "ellipse") {
    t <- seq(0, 2 * pi, length.out = 120)
    px <- x + w / 2 * cos(t)
    py <- y + h / 2 * sin(t)
  } else {
    px <- c(x - w / 2, x + w / 2, x + w / 2, x - w / 2)
    py <- c(y - h / 2, y - h / 2, y + h / 2, y + h / 2)
  }
  tibble::tibble(id = id, px = px, py = py)
}

# x of a node's left boundary at height y_at, so arrows end on the outline
sem_shape_left_x <- function(shape, x, y, w, h, inset, y_at) {
  dy <- pmin(abs(y_at - y) / (h / 2), 1)
  if (shape == "hexagon") {
    x - w / 2 + inset * dy
  } else if (shape == "ellipse") {
    x - w / 2 * sqrt(1 - dy^2)
  } else {
    rep(x - w / 2, length(y_at))
  }
}

# Figure-only number formats with a typographic minus sign
fmt_fig <- function(x) sub("-", "\u2212", fmt3(x), fixed = TRUE)
fmt_loading <- function(x) format(round(x, 3))

# Values shown in Figure 2: paths to MeasuresSelf, weights of the first-order
# constructs on SocialInfluence, R2 and the loading of single-item constructs
sem_figure_values <- function(bst_model, bst_summary) {
  paths <- tidy_seminr_boot(bst_summary$bootstrapped_paths) |>
    dplyr::filter(to == "MeasuresSelf", from %in% sem_predictors)
  hoc_weights <- tidy_seminr_boot(bst_summary$bootstrapped_weights) |>
    dplyr::filter(to == "SocialInfluence", from %in% sem_first_order)
  stopifnot(nrow(paths) == length(sem_predictors),
            nrow(hoc_weights) == length(sem_first_order))
  list(
    paths = paths,
    hoc_weights = hoc_weights,
    r2 = bst_model$rSquared["Rsq", "MeasuresSelf"],
    loadings = tidy_seminr_boot(bst_summary$bootstrapped_loadings)
  )
}

# Writes the construct-level path figure (ggplot2) as PNG (600 dpi) and PDF
# and returns both paths. 17 cm wide (text width of rsproca_new.cls: 170 mm).
write_sem_path_figure <- function(bst_model, bst_summary, png_file, pdf_file,
                                  width_cm = 17, height_cm = 11) {
  v <- sem_figure_values(bst_model, bst_summary)
  pt <- function(x) x / ggplot2::.pt

  # Layout in cm on a width_cm x height_cm canvas
  pred_x <- 7.0; pred_w <- 4.2; pred_h <- 0.95; pred_inset <- 0.35
  fo_x <- 1.35; fo_w <- 2.3; fo_h <- 0.75
  out_x <- 14.6; out_w <- 4.2; out_h <- 4.6; out_inset <- 0.9
  pred_y <- seq(8.6, 1.0, length.out = length(sem_predictors))
  out_y <- mean(pred_y)
  fo_y <- pred_y[1] + c(1.5, 0.5, -0.5, -1.5) * 1.0

  nodes <- dplyr::bind_rows(
    tibble::tibble(construct = sem_predictors, x = pred_x, y = pred_y, w = pred_w, h = pred_h),
    tibble::tibble(construct = sem_first_order, x = fo_x, y = fo_y, w = fo_w, h = fo_h),
    tibble::tibble(construct = "MeasuresSelf", x = out_x, y = out_y, w = out_w, h = out_h)
  ) |>
    dplyr::mutate(
      shape = sem_construct_shape(bst_model, construct),
      inset = dplyr::case_when(construct == "MeasuresSelf" ~ out_inset,
                               shape == "hexagon" ~ pred_inset,
                               TRUE ~ 0),
      fill = dplyr::case_when(construct == "MeasuresSelf" ~ "grey85",
                              shape == "rectangle" ~ "white",
                              TRUE ~ "grey95"),
      label = unname(sem_construct_labels[construct])
    )
  stopifnot(!anyNA(nodes$shape))
  node_at <- function(cn) nodes[match(cn, nodes$construct), ]

  outlines <- purrr::pmap_dfr(
    dplyr::select(nodes, id = construct, shape, x, y, w, h, inset),
    sem_shape_outline
  ) |>
    dplyr::left_join(dplyr::select(nodes, id = construct, fill), by = "id")

  # Second text line inside a node: loading of single-item reflective
  # constructs, R2 of the outcome
  single_item <- nodes |>
    dplyr::filter(shape == "ellipse") |>
    dplyr::left_join(dplyr::select(v$loadings, construct = to, loading = estimate),
                     by = "construct")
  node_text <- nodes |>
    dplyr::filter(construct != "MeasuresSelf") |>
    dplyr::mutate(ty = dplyr::if_else(shape == "ellipse", y + 0.14, y),
                  size_mm = pt(dplyr::if_else(shape == "rectangle", 8.5, 9)))
  sub_text <- dplyr::bind_rows(
    tibble::tibble(x = single_item$x, y = single_item$y - 0.2,
                   label = paste0("\u03bb = ", fmt_loading(single_item$loading))),
    tibble::tibble(x = out_x, y = out_y - 0.6,
                   label = paste0("R\u00b2 = ", fmt_fig(v$r2)))
  )

  # Structural paths: predictor's right end -> fanned points on the outcome's outline
  out_node <- node_at("MeasuresSelf")
  path_df <- v$paths |>
    dplyr::mutate(
      i = match(from, sem_predictors),
      x_from = node_at(from)$x + node_at(from)$w / 2,
      y_from = node_at(from)$y,
      y_to = out_y + seq(1.9, -1.9, length.out = length(sem_predictors))[i],
      x_to = sem_shape_left_x(out_node$shape, out_node$x, out_node$y, out_node$w,
                              out_node$h, out_node$inset, y_to),
      significant = stars != "",
      x_lab = x_from + 0.45 * (x_to - x_from),
      y_lab = y_from + 0.45 * (y_to - y_from),
      label = paste0("\u03b2 = ", fmt_fig(estimate), stars, "\n[",
                     fmt_fig(ci_low), ", ", fmt_fig(ci_high), "]")
    )

  # Outer weights of the first-order constructs on SocialInfluence
  si_node <- node_at("SocialInfluence")
  w_df <- v$hoc_weights |>
    dplyr::mutate(
      i = match(from, sem_first_order),
      x_from = node_at(from)$x + node_at(from)$w / 2,
      y_from = node_at(from)$y,
      y_to = si_node$y + c(0.3, 0.1, -0.1, -0.3)[i],
      x_to = sem_shape_left_x(si_node$shape, si_node$x, si_node$y, si_node$w,
                              si_node$h, si_node$inset, y_to),
      significant = stars != "",
      x_lab = x_from + 0.4 * (x_to - x_from),
      y_lab = y_from + 0.4 * (y_to - y_from),
      label = paste0("w = ", fmt_fig(estimate), stars)
    )

  # Key for the shapes and line types (bottom left, below the first-order constructs)
  key_y <- c(3.0, 2.3, 1.6, 0.9)
  key_shapes <- dplyr::bind_rows(
    sem_shape_outline("k_hex", "hexagon", 0.6, key_y[1], 0.7, 0.4, 0.15),
    sem_shape_outline("k_ell", "ellipse", 0.6, key_y[2], 0.7, 0.4, 0),
    sem_shape_outline("k_rect", "rectangle", 0.6, key_y[3], 0.7, 0.4, 0)
  ) |>
    dplyr::mutate(fill = dplyr::if_else(id == "k_rect", "white", "grey95"))
  key_text <- tibble::tibble(
    x = 1.1, y = key_y,
    label = c("Composite (mode B)", "Reflective, single item",
              "First-order construct score", "Not significant (p \u2265 .05)")
  )

  col_sig <- "grey10"; col_ns <- "grey55"
  arrow_spec <- grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")

  p <- ggplot2::ggplot() +
    # arrows first, shapes on top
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
    ggplot2::geom_polygon(
      data = outlines,
      ggplot2::aes(x = px, y = py, group = id, fill = fill),
      colour = "grey20", linewidth = 0.4
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(
      data = node_text,
      ggplot2::aes(x = x, y = ty, label = label, size = size_mm),
      colour = "black", lineheight = 0.9
    ) +
    ggplot2::annotate("text", x = out_x, y = out_y + 0.3,
                      label = "Protective Behaviour\nIntention",
                      size = pt(9.5), fontface = "bold", lineheight = 0.9) +
    ggplot2::geom_text(data = sub_text, ggplot2::aes(x = x, y = y, label = label),
                       size = pt(8.5)) +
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
    # header of the first-order column
    ggplot2::annotate("text", x = fo_x - fo_w / 2, y = max(fo_y) + fo_h / 2 + 0.3,
                      label = "Perceived behaviour of", size = pt(8), fontface = "italic",
                      hjust = 0) +
    # key
    ggplot2::geom_polygon(
      data = key_shapes,
      ggplot2::aes(x = px, y = py, group = id, fill = fill),
      colour = "grey20", linewidth = 0.3
    ) +
    ggplot2::annotate("segment", x = 0.25, xend = 0.95, y = key_y[4], yend = key_y[4],
                      colour = col_ns, linetype = "22", linewidth = 0.4) +
    ggplot2::geom_text(data = key_text, ggplot2::aes(x = x, y = y, label = label),
                       size = pt(7.5), hjust = 0, colour = "grey20") +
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

# Alternative Figure 2 drawn by seminr itself: dot_graph(structure_only = TRUE),
# laid out by Graphviz with seminr's shapes and edge labels, adapted in three
# ways: construct names in words, the loading of the single-item construct in
# its ellipse, and the four first-order constructs (rectangles) with their
# weights on SocialInfluence, which seminr's structure-only plot leaves out.
# Export: seminr::save_plot() needs the rsvg package, which is not installed,
# so the SVG is rasterised with magick at 600 dpi; the PDF therefore holds a
# raster image, not vector graphics.
write_sem_path_figure_seminr <- function(bst_model, bst_summary, png_file, pdf_file,
                                         width_cm = 17) {
  v <- sem_figure_values(bst_model, bst_summary)
  thm <- seminr::seminr_theme_create(
    sm.edge.boot.show_ci = TRUE, sm.edge.boot.show_p_stars = TRUE,
    sm.edge.boot.show_t_value = FALSE, sm.edge.boot.show_p_value = FALSE
  )
  dot <- seminr::dot_graph(bst_model, theme = thm, structure_only = TRUE)

  # Node size follows the label instead of seminr's fixed size; the margin
  # leaves room for the rendering font, which is wider than the font metrics
  # Graphviz uses for the layout
  dot <- sub("fixedsize = true", "fixedsize = false,
margin = \"0.3,0.12\"", dot, fixed = TRUE)
  relabel <- function(dot, cn, new) {
    old <- paste0("label=<<B>", cn, " </B>")
    if (!grepl(old, dot, fixed = TRUE)) stop("seminr DOT label not found for ", cn)
    sub(old, paste0("label=<", new), dot, fixed = TRUE)
  }
  for (cn in setdiff(sem_predictors, "RiskPerception")) {
    dot <- relabel(dot, cn, paste0("<B>", sem_construct_labels[[cn]], "</B>"))
  }
  risk_loading <- v$loadings$estimate[v$loadings$to == "RiskPerception"]
  dot <- relabel(dot, "RiskPerception",
                 paste0("<B>", sem_construct_labels[["RiskPerception"]],
                        "</B><BR /><FONT POINT-SIZE='10'>\u03bb = ",
                        fmt_loading(risk_loading), "</FONT>"))
  dot <- relabel(dot, "MeasuresSelf",
                 "<B>Protective Behaviour</B><BR /><B>Intention</B>")

  # First-order constructs of SocialInfluence and their weights
  fo_nodes <- paste0('"', sem_first_order, '" [label=<', sem_construct_labels[sem_first_order],
                     '>, shape = box, style = filled, fillcolor = white, color = black, fontname = helvetica, fontsize = 12, margin = "0.2,0.08"]')
  w <- v$hoc_weights[match(sem_first_order, v$hoc_weights$from), ]
  fo_edges <- paste0('"', w$from, '" -> {"SocialInfluence"}[label = < w = ', fmt3(w$estimate),
                     w$stars, ' >, penwidth = 1, style = solid, color = black, fontname = helvetica, fontsize = 9, dir = both, arrowhead = normal, arrowtail = none]')
  rank_same <- paste0("{rank = same; ", paste0('"', sem_predictors, '"', collapse = "; "), "}")
  hoc_part <- paste(c("", "// First-order constructs of SocialInfluence (construct scores)",
                      fo_nodes, fo_edges, rank_same, ""), collapse = "\n")
  dot <- sub("\\}\\s*$", paste0(hoc_part, "\n}"), dot)

  svg <- DiagrammeRsvg::export_svg(DiagrammeR::grViz(dot))
  svg_file <- tempfile(fileext = ".svg")
  on.exit(unlink(svg_file), add = TRUE)
  writeLines(svg, svg_file, useBytes = TRUE)

  # Rasterise at the density that gives width_cm at 600 dpi
  width_72 <- magick::image_info(magick::image_read(svg_file, density = 72))$width
  target_px <- round(width_cm / 2.54 * 600)
  img <- magick::image_read(svg_file, density = 72 * target_px / width_72)
  img <- magick::image_background(img, "white")

  for (f in c(png_file, pdf_file)) {
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  }
  magick::image_write(img, png_file, format = "png", density = "600x600")
  magick::image_write(img, pdf_file, format = "pdf", density = "600x600")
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
  # Minus signs (AN-13), inserted after kbl() has escaped the text, so "$-$" stays
  # math. Only the number cells may match: no label, variable or group header can.
  if (any(grepl(latex_minus_pattern, c(tab$label, tab$variable, tab$group), perl = TRUE))) {
    stop("write_sem_indicator_table: a label contains a number with a leading hyphen", call. = FALSE)
  }
  writeLines(latex_minus(as.character(tex)), tex_file)

  c(tex_file, csv_file)
}
