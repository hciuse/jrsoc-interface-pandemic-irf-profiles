# Supplementary figure: share of participants per response profile across the
# classification thresholds 0-10 (manuscript figures/supp/group_distribution_by_sensitivity.png,
# APP_supplementary.tex).
#
# Ported from the obbs-shiny app: modules/sensitivity_module.R (line chart with
# "Show Grouped Classes" and "Enhance Class Visibility") and the data preparation
# in helpers/data_helpers.R. The computation, drawing order and theme are the
# app's. Differences: the app shows one context at a time (default
# Country_Distancing); here `contexts = NULL` pools all 12 scenarios. The lines
# carry the profile names and the colours of Figure 1 (profile_names and
# profile_colours, R/profile_colours.R) instead of the app's codes and colours.
# For legibility in print: one tick per integer threshold, the titles name the
# classification threshold, end labels that would overlap are moved apart, and
# the x axis extends further to the right so the profile names fit.
# The app renders at 72 dpi x the screen's pixel ratio; the manuscript copy is
# 2860 x 925 px at 144 dpi (pixel ratio 2), the defaults below.

# Profile order used by the app (global.R: new_group_order)
sensitivity_group_order <- c("pos-inf", "no-inf", "neg-inf", "pos-neg", "neg-pos")

# Share of each profile (percent of classified observations) per threshold.
# `classified_file` is cleaned_data/classified.csv (target export_shiny_data).
sensitivity_group_shares <- function(classified_file, contexts = NULL) {
  long <- readr::read_csv(classified_file, show_col_types = FALSE) |>
    dplyr::select(dplyr::matches("^group_.*_s\\d+$")) |>
    tidyr::pivot_longer(dplyr::everything(),
                        names_to = c("context", "sensitivity"),
                        names_pattern = "^group_(.*)_s(\\d+)$",
                        values_to = "group") |>
    dplyr::mutate(sensitivity = as.numeric(sensitivity))
  if (!is.null(contexts)) {
    if (!all(contexts %in% long$context)) {
      stop("sensitivity_group_shares: unknown context(s): ",
           paste(setdiff(contexts, long$context), collapse = ", "), call. = FALSE)
    }
    long <- dplyr::filter(long, context %in% contexts)
  }
  shares <- long |>
    dplyr::filter(!is.na(group)) |>
    dplyr::count(sensitivity, group) |>
    dplyr::group_by(sensitivity) |>
    dplyr::mutate(percent = n / sum(n) * 100) |>
    dplyr::ungroup() |>
    # Row order as in the app: thresholds ascending, profiles in the app's order
    dplyr::arrange(sensitivity, factor(group, levels = sensitivity_group_order)) |>
    # Profile name for the colour and the end label; `group` keeps the code
    dplyr::mutate(category = unname(profile_names[as.character(group)]))
  if (anyNA(shares$category)) {
    stop("sensitivity_group_shares: unknown group code(s): ",
         paste(unique(shares$group[is.na(shares$category)]), collapse = ", "), call. = FALSE)
  }
  shares
}

# `label_gap`: minimum vertical distance between two end labels, in percentage
# points (2 points is about 30 px at the default size, more than one text line).
plot_group_distribution_by_sensitivity <- function(shares, label_gap = 2) {
  # Direct labels at the right-most threshold of each profile
  last_points <- shares |>
    dplyr::group_by(category) |>
    dplyr::filter(sensitivity == max(sensitivity)) |>
    dplyr::ungroup()
  # Labels that end closer than `label_gap` (pos-inf and pos-neg at threshold 10)
  # are moved apart vertically: in order of height, consecutive labels at least
  # `label_gap` apart, with the smallest total shift (isotonic regression of
  # height - rank * gap). Labels that are far enough apart stay where they are.
  o <- order(last_points$percent)
  rank_gap <- (seq_along(o) - 1) * label_gap
  last_points$label_y <- NA_real_
  last_points$label_y[o] <- stats::isoreg(last_points$percent[o] - rank_gap)$yf + rank_gap
  # The thresholds are integers (0-10); one tick per threshold
  thresholds <- sort(unique(shares$sensitivity))
  # group = code: lines drawn in the app's order (alphabetical codes)
  ggplot2::ggplot(shares, ggplot2::aes(x = sensitivity, y = percent,
                                       color = category, group = group)) +
    ggplot2::geom_line(linewidth = 1.5) +
    ggplot2::geom_point(size = 4, shape = 21, fill = "white", stroke = 1.5) +
    ggplot2::geom_text(data = last_points, ggplot2::aes(y = label_y, label = category),
                       hjust = -0.2, vjust = 0.5, size = 3.5) +
    # Left as ggplot's default (5 % of 0-10); right: room for the profile names
    ggplot2::scale_x_continuous(breaks = thresholds,
                                labels = as.character(thresholds),
                                expand = ggplot2::expansion(add = c(0.5, 1.2))) +
    # Figure 1 colours; legend order (if shown) as in Figure 1
    ggplot2::scale_color_manual(values = profile_colours, breaks = names(profile_colours)) +
    ggplot2::labs(title = "Group Distribution by Classification Threshold",
                  x = "Classification threshold (points)",
                  y = "Percentage of Participants",
                  color = "Group") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "none",
      legend.key.size = ggplot2::unit(1.2, "cm"),
      legend.text = ggplot2::element_text(size = 10),
      axis.title = ggplot2::element_text(size = 12),
      axis.text = ggplot2::element_text(size = 10),
      plot.title = ggplot2::element_text(size = 14, face = "bold")
    ) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(scale = 1))
}

# Writes the figure as PNG (same device as the other print figures, export_plot());
# returns the path
write_group_distribution_by_sensitivity <- function(classified_file, png_file, contexts = NULL,
                                                    width = 2860, height = 925, res = 144) {
  p <- plot_group_distribution_by_sensitivity(sensitivity_group_shares(classified_file, contexts))
  dir.create(dirname(png_file), showWarnings = FALSE, recursive = TRUE)
  grDevices::png(filename = png_file, width = width, height = height, res = res)
  print(p)
  grDevices::dev.off()
  png_file
}
