# Export empirical social-influence group profiles as input for the
# agent-based model (Julia side).
#
# For each social-influence group (classified at slope sensitivity `sensitivity`,
# i.e. columns group_<Context>_<Measure>_s<k>), computes the mean normalized
# IRF y-values at x = 0, 50, and 100, pooled over all reference contexts
# (Household, Friends, Work, Country) and measures (Mask, Distancing).
# Vaccination is excluded because the ABM models repeated protective behaviors.
# Rows without a group classification (e.g. missing context data) are dropped.

export_abm_profiles <- function(data, output_files, sensitivity = 2) {
  contexts <- c("Household", "Friends", "Work", "Country")
  measures <- c("Mask", "Distancing")

  # Profile labels follow the class scheme in R/irf_pattern_classes.R
  group_profile_map <- c(
    "no-inf" = "Individualists",
    "pos-inf" = "Conformers",
    "neg-inf" = "Rationalists",
    "pos-neg" = "Overprotectors",
    "neg-pos" = "Risk-Takers"
  )

  group_cols <- paste0(
    "group_",
    rep(contexts, each = length(measures)),
    "_",
    rep(measures, times = length(contexts)),
    "_s", sensitivity
  )
  y_cols <- paste0(
    rep(c("low_y_", "mid_y_", "high_y_"), each = length(contexts) * length(measures)),
    rep(contexts, each = length(measures)),
    "_",
    rep(measures, times = length(contexts))
  )

  missing_cols <- setdiff(c(group_cols, y_cols), names(data))
  if (length(missing_cols) > 0) {
    stop("export_abm_profiles: missing columns in classified data: ",
         paste(missing_cols, collapse = ", "))
  }

  profiles <- data |>
    select(all_of(c(group_cols, y_cols))) |>
    # Reshape to one row per respondent x context x measure
    pivot_longer(
      everything(),
      names_to = c(".value", "context", "measure"),
      names_pattern = "(low_y|mid_y|high_y|group)_(Household|Friends|Work|Country)_(Mask|Distancing)(?:_s[0-9]+)?"
    ) |>
    filter(!is.na(group)) |>
    group_by(group) |>
    summarise(
      y_0 = mean(low_y, na.rm = TRUE),
      y_50 = mean(mid_y, na.rm = TRUE),
      y_100 = mean(high_y, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    ) |>
    mutate(
      group_code = group,
      profile = unname(group_profile_map[group]),
      across(c(y_0, y_50, y_100), \(y) round(y, 2))
    ) |>
    arrange(match(group_code, names(group_profile_map))) |>
    select(group_code, profile, y_0, y_50, y_100, n)

  # Write identical copies to each output path
  for (output_file in output_files) {
    write_csv(profiles, output_file)
  }

  return(profiles)
}
