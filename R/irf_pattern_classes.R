# Methods figure (30_methods.tex:110): schematic of the nine IRF pattern classes.
# irf_pattern_classes_plot() returns the ggplot; write_irf_pattern_classes() saves
# it as PNG (300 dpi) and PDF, 8 x 7 in, for the target irf_pattern_classes_files.
# No top-level side effects: tar_source() sources this file whenever the pipeline loads.

# --------------------------------------------------------------------------
# Schematic: Nine IRF Pattern Classes
#
# D1 = baseline − low-adherence intention
#      positive ("up")   → curve rises left-to-mid  (own intention falls when others decrease)
#      zero     ("flat") → no change
#      negative ("down") → curve falls left-to-mid  (own intention rises when others decrease)
#
# D2 = high-adherence intention − baseline
#      positive ("up")   → curve rises mid-to-right (own intention rises when others increase)
#      zero     ("flat") → no change
#      negative ("down") → curve falls mid-to-right (own intention falls when others increase)
#
# Exact group mapping from analysis code:
#   up-up     pos-inf  Conformers      (pure)
#   up-flat   pos-inf  Conformers      (partial)
#   flat-up   pos-inf  Conformers      (partial)
#   flat-flat no-inf   Individualists  (pure)
#   up-down   pos-neg  Overprotectors  (pure)
#   down-up   neg-pos  Risk-Takers     (pure)
#   down-down neg-inf  Rationalists    (pure)
#   down-flat neg-inf  Rationalists    (partial)
#   flat-down neg-inf  Rationalists    (partial)
# --------------------------------------------------------------------------

irf_pattern_classes_plot <- function() {
  DELTA <- 20
  MID   <- 50

  # Viridis colours in the same group order as the regression-curve figure
  # (pos-inf, no-inf, neg-inf, pos-neg, neg-pos), so each profile keeps an
  # identical colour across figures.
  group_levels <- c("Conformers", "Individualists", "Rationalists",
                    "Overprotectors", "Risk-Takers")
  profile_colours <- setNames(viridisLite::viridis(5), group_levels)

  cells <- tibble(
    dec_response = rep(c("Decreases", "Unchanged", "Increases"), each = 3),
    inc_response = rep(c("Increases", "Unchanged", "Decreases"), times = 3)
  ) |>
    mutate(
      y_low = case_when(
        dec_response == "Decreases" ~ MID - DELTA,
        dec_response == "Unchanged" ~ MID,
        dec_response == "Increases" ~ MID + DELTA
      ),
      y_mid  = MID,
      y_high = case_when(
        inc_response == "Increases" ~ MID + DELTA,
        inc_response == "Unchanged" ~ MID,
        inc_response == "Decreases" ~ MID - DELTA
      ),
      # All nine cells assigned to a profile
      profile = case_when(
        dec_response == "Decreases" & inc_response == "Increases" ~ "Conformers",
        dec_response == "Decreases" & inc_response == "Unchanged"  ~ "Conformers",
        dec_response == "Unchanged" & inc_response == "Increases"  ~ "Conformers",
        dec_response == "Unchanged" & inc_response == "Unchanged"  ~ "Individualists",
        dec_response == "Decreases" & inc_response == "Decreases"  ~ "Overprotectors",
        dec_response == "Increases" & inc_response == "Increases"  ~ "Risk-Takers",
        dec_response == "Increases" & inc_response == "Decreases"  ~ "Rationalists",
        dec_response == "Increases" & inc_response == "Unchanged"  ~ "Rationalists",
        dec_response == "Unchanged" & inc_response == "Decreases"  ~ "Rationalists"
      ),
      # Pure cells are the five canonical profiles
      is_pure = case_when(
        dec_response == "Decreases" & inc_response == "Increases" ~ TRUE,
        dec_response == "Unchanged" & inc_response == "Unchanged" ~ TRUE,
        dec_response == "Decreases" & inc_response == "Decreases" ~ TRUE,
        dec_response == "Increases" & inc_response == "Increases" ~ TRUE,
        dec_response == "Increases" & inc_response == "Decreases" ~ TRUE,
        TRUE ~ FALSE
      ),
      dec_response = factor(dec_response, levels = c("Decreases", "Unchanged", "Increases")),
      inc_response = factor(inc_response, levels = c("Increases", "Unchanged", "Decreases"))
    )

  # Long format for geom_line / geom_point
  plot_data <- cells |>
    pivot_longer(c(y_low, y_mid, y_high), names_to = "point", values_to = "y") |>
    mutate(
      x = case_when(
        point == "y_low"  ~   0,
        point == "y_mid"  ~  50,
        point == "y_high" ~ 100
      )
    )

  cells <- cells |>
    mutate(profile = factor(profile, levels = group_levels))

  # Background colour: a faint whisper of the group colour, pure cells slightly stronger
  bg_data <- cells |>
    mutate(fill_colour = if_else(
      is_pure,
      colorspace::lighten(profile_colours[as.character(profile)], amount = 0.95),
      colorspace::lighten(profile_colours[as.character(profile)], amount = 0.97)
    ))

  # In-cell labels: bold for pure, italic for partial, neutral colour
  lbl_data <- cells |>
    mutate(
      x        = 50,
      y        = MID + DELTA + 9,
      fontface = if_else(is_pure, "bold", "italic")
    )

  # --------------------------------------------------------------------------
  # Plot
  # --------------------------------------------------------------------------

  p <- ggplot(plot_data, aes(x, y)) +
    geom_rect(
      data        = bg_data,
      aes(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf, fill = I(fill_colour)),
      colour      = NA,
      inherit.aes = FALSE
    ) +
    geom_hline(yintercept = MID, linetype = "dashed", colour = "grey50", linewidth = 0.4) +
    geom_line(aes(colour = profile), linewidth = 1.5, alpha = 0.9) +
    geom_point(colour = "grey20", fill = "white", size = 2.2, shape = 21, stroke = 1.3) +
    geom_text(
      data        = lbl_data,
      aes(x, y, label = profile, fontface = fontface),
      colour      = "grey15",
      size        = 2.8,
      inherit.aes = FALSE
    ) +
    facet_grid(dec_response ~ inc_response, switch = "y") +
    scale_colour_manual(values = profile_colours, guide = "none") +
    scale_x_continuous(
      breaks = c(0, 50, 100),
      labels = c("Low", "Mid", "High")
    ) +
    scale_y_continuous(
      limits = c(MID - DELTA - 14, MID + DELTA + 14),
      breaks = MID,
      labels = "Baseline"
    ) +
    labs(
      x = "Perception of others' willingness to engage in protective behavior (normalized: 0 = Low, 50 = Mid, 100 = High)",
      y = "Participants' willingness to engage in protective behaviors"
    ) +
    theme_bw(base_size = 10) +
    theme(
      strip.background = element_rect(fill = "grey92", colour = "grey70"),
      strip.text       = element_text(size = 9),
      strip.placement  = "outside",
      panel.spacing    = unit(0.5, "lines"),
      panel.border     = element_rect(colour = "grey60"),
      axis.text.x      = element_text(size = 8),
      axis.text.y      = element_text(size = 8)
    )

  p
}

write_irf_pattern_classes <- function(png_file, pdf_file) {
  p <- irf_pattern_classes_plot()
  ggplot2::ggsave(png_file, plot = p, width = 8, height = 7, dpi = 300)
  ggplot2::ggsave(pdf_file, plot = p, width = 8, height = 7, device = grDevices::cairo_pdf)
  c(png_file, pdf_file)
}
