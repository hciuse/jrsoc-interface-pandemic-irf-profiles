# One colour per response profile for every figure that colours the profiles.
# These are the colours of Figure 1 (R/irf_pattern_classes.R) and Figure 3
# (reports/04_irf_analysis.qmd), which both draw viridisLite::viridis(5) in this
# order (Figure 1's profile order, Figure 3's legend order). Used by
# R/07_sensitivity_figure.R and by the figures of reports 06 and 08 (which
# source this file).
profile_colours <- c(
  "Conformers"     = "#440154",
  "Individualists" = "#3B528B",
  "Rationalists"   = "#21908C",
  "Overprotectors" = "#5DC863",
  "Risk-Takers"    = "#FDE725"
)

# Profile name of each group code in the classified data (cleaned_data/classified.csv)
profile_names <- c(
  "pos-inf" = "Conformers",
  "no-inf"  = "Individualists",
  "neg-inf" = "Rationalists",
  "pos-neg" = "Overprotectors",
  "neg-pos" = "Risk-Takers"
)
