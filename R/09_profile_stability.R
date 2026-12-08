# Profile change within persons: how often a participant is assigned to more
# than one response profile across the scenarios in which they are classified.
# From cleaned_data/classified.csv (target export_shiny_data), one row per
# participant and one column group_<context>_<measure>_s<threshold> per scenario
# (NA: not classified in that scenario). Used by the target profile_stability_file.

# One row per value: the number of participants, the number classified in at
# least two scenarios (the base of the other values), the share of these with
# more than one profile, the share with one profile in all their classified
# scenarios, and the mean number of distinct profiles per participant.
profile_stability <- function(classified_file, threshold = 2) {
  d <- readr::read_csv(classified_file, show_col_types = FALSE)
  cols <- grep(paste0("^group_.*_s", threshold, "$"), names(d), value = TRUE)
  if (length(cols) != 12) {
    stop("profile_stability: expected 12 scenario columns for threshold ", threshold,
         ", found ", length(cols), call. = FALSE)
  }
  g <- as.matrix(d[cols])
  n_classified <- rowSums(!is.na(g))
  n_profiles <- apply(g, 1, function(x) length(unique(x[!is.na(x)])))
  base <- n_classified >= 2
  tibble::tibble(
    quantity = c("participants", "participants_classified_2plus",
                 "share_more_than_one_profile", "share_one_profile",
                 "mean_distinct_profiles"),
    value = c(nrow(d), sum(base),
              100 * mean(n_profiles[base] > 1), 100 * mean(n_profiles[base] == 1),
              mean(n_profiles[base])),
    unit = c("participants", "participants", "%", "%", "profiles"),
    base = c("all rows of the classified data", "all participants",
             rep("participants classified in at least two scenarios", 3)),
    threshold = paste0("s", threshold)
  )
}

# Writes profile_stability() as CSV; returns the path
write_profile_stability <- function(classified_file, csv_file, threshold = 2) {
  out <- profile_stability(classified_file, threshold)
  dir.create(dirname(csv_file), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(out, csv_file)
  csv_file
}
