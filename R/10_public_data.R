# Public dataset (data record) and the public-data mode of the pipeline.
#
# The participants agreed that their attitude and belief data are published
# without detailed sociodemographic data, with minimal generalised
# sociodemographic data only (gender, age group, federal state, occupational
# group). write_public_dataset() therefore writes public_data/obbs_public.csv
# with the survey items the analyses use, the classified response profiles and
# these demographics, and leaves out every identifier, time stamp, free-text
# answer and detailed sociodemographic variable (public_dropped_columns). Rows
# are in random order and carry a new random number.
#
# Public-data mode (_targets.R): when neither the raw export nor the cleaned data
# are present but public_data/obbs_public.csv is, read_public_data() rebuilds
# fixed_other_complete_data from it, and every target that needs a column the
# public dataset leaves out is replaced by public_mode_skip().

# Columns of fixed_other_complete_data that the public dataset keeps
# (in their order in the data), before the derived AgeGroup and the profiles
public_kept_pattern <- paste0(
  "^(Gender|State|Job|HiContactJob)$|^Media(Frequency|Usage)_|^TrustInstitutions_|",
  "^C19|^CostsSelf_|^MeasuresSelf_|^Measures(Household|Friends|Work|Country)_|^Change(More|Less)"
)

# Every other column of fixed_other_complete_data, with the reason it is left out
public_dropped_columns <- tibble::tribble(
  ~column, ~reason,
  "id", "identifier (running number of the survey records)",
  "ID", "identifier (respondent ID of the panel provider)",
  "seed", "identifier (survey randomisation seed, unique per respondent)",
  "submitdate", "time stamp",
  "startdate", "time stamp",
  "datestamp", "time stamp",
  "Timestamp1", "time stamp",
  "lastpage", "technical survey field (the same value for every participant)",
  "startlanguage", "technical survey field (the same value for every participant)",
  "AgeCheck", "technical survey field (age screening; the same value for every participant)",
  "AttentionCheck", "attention check (passed by every participant in the data)",
  "AttCheckScen1", "attention check (passed by every participant in the data)",
  "AttCheckScen2", "attention check (passed by every participant in the data)",
  "Gender_other", "free-text answer",
  "State_other", "free-text answer",
  "EducationGeneral_other", "free-text answer",
  "EducationVocational_other", "free-text answer",
  "Job_other", "free-text answer",
  "Comments", "free-text answer",
  "AgeCurrent", "exact age (detailed sociodemographic; replaced by AgeGroup)",
  "AgexGenderQuota", "quota cell gender x age group (the same information as Gender and AgeGroup)",
  "EducationGeneral", "school education (detailed sociodemographic)",
  "EducationVocational", "vocational education (detailed sociodemographic)",
  "Job_Agri", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_ProdManu", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Construct", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Science", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Transport", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Trade", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Admin", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Health", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Arts", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Military", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Pensioner", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_JobLess", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "Job_Edu", "occupational areas, several per person (detailed; Job keeps the occupational group)",
  "LeftRight_LeftRight", "political orientation (detailed sociodemographic)",
  "RuralUrban_RuralUrban", "rural or urban residence (detailed sociodemographic)",
  "HouseholdSize", "household size (detailed sociodemographic)"
)

# Occupational groups (answer options of the occupation question); a free-text
# occupation becomes "Other"
public_job_groups <- c(
  Agri = "agriculture, forestry, animal husbandry and horticulture",
  ProdManu = "extraction of raw materials, production and manufacturing",
  Construct = "construction, architecture, surveying and building services",
  Science = "natural sciences, geography and computer science",
  Transport = "transport, logistics, protection and security",
  Trade = "commercial services, trade, sales, hotels and tourism",
  Admin = "business organisation, accounting, law and administration",
  Health = "health care, social services, teaching and education",
  Arts = "humanities, social sciences, economics, media, art, culture and design",
  Military = "military",
  Pensioner = "retired",
  JobLess = "seeking work",
  Edu = "in education or training (school, university, apprenticeship)",
  Other = "other (free-text answer)"
)

# Age groups: the bands of the age x gender quota (data/agexgender_quotas.csv)
public_age_breaks <- c(18, 30, 40, 50, 60, Inf)
public_age_groups <- c("18-29", "30-39", "40-49", "50-59", "60+")

# English label of every public column
public_column_label <- function(v) {
  ref <- c(Self = "I personally", Household = "People in my household",
           Friends = "People in my circle of friends", Work = "People in my work environment",
           Country = "The citizens of Germany")
  ref_obj <- c(Household = "the people in my household", Friends = "the people in my circle of friends",
               Work = "the people in my work environment", Country = "the citizens of Germany")
  c19 <- c(C19Risk = "consider COVID-19 dangerous", C19Mask = "consider it important to wear a mask",
           C19Measures = "think the measures to contain COVID-19 were necessary",
           C19Comm = "think the measures to contain COVID-19 were sufficiently justified in communication")
  act <- c(Mask = "wear a mask", Distancing = "follow distancing rules",
           Vaccination = "get a recommended vaccination")
  media <- c(Newspaper = "daily or weekly newspapers", Magazines = "magazines",
             PubSB = "public broadcasting (ARD, ZDF, WDR, etc.)", PrivSB = "private broadcasting (RTL, SAT1, etc.)",
             Blogs = "blogs", FB = "Facebook", Insta = "Instagram", Twitter = "Twitter/X", TikTok = "TikTok",
             YouTube = "YouTube", Podcasts = "Podcasts")
  scale100 <- "(0 = not at all, 100 = whenever necessary)"
  trust_labels <- c(Phd = "the local public health office", Shm = "the health ministry of the federal state",
                    Fhm = "the Federal Ministry of Health", Rki = "the Robert Koch Institute (RKI)",
                    Bzg = "the Federal Centre for Health Education (BZgA)",
                    Med = "medical professional societies (e.g. German Medical Association)",
                    Sci = "science", Sgo = "the state government", Fgo = "the federal government",
                    Who = "the World Health Organization (WHO)",
                    Stiko = "the Standing Committee on Vaccination (STIKO)",
                    Gen = "institutions in general (summary)")
  part <- function(x, i) strsplit(x, "_")[[1]][i]
  if (v == "public_id") return("Random participant number for this dataset (rows are in random order)")
  if (v == "Gender") return("Gender (a free-text answer counts as 'Ich möchte nicht antworten', no answer)")
  if (v == "AgeGroup") return("Age group in years (the bands of the age x gender quota)")
  if (v == "State") return("Federal state of residence")
  if (v == "Job") return(paste0("Occupational group (first area ticked): ",
                                paste(names(public_job_groups), public_job_groups, sep = " = ", collapse = "; ")))
  if (v == "HiContactJob") return("Works in a job with contact to many people (more than 20 per day): Ja = yes, Nein = no")
  if (v == "MediaFrequency_Trad") return("How often do you use traditional media (e.g. newspaper, radio, TV) to inform yourself about world events?")
  if (v == "MediaFrequency_New") return("How often do you use new media (e.g. social media, blogs, podcasts) to inform yourself about world events?")
  if (grepl("^MediaUsage_", v)) return(paste0("To inform myself about world events I use, among others: ", media[[part(v, 2)]]))
  if (grepl("^TrustInstitutions_", v)) return(paste0("Trust that ", trust_labels[[part(v, 2)]],
                                                     " can deal well and correctly with epidemics"))
  if (grepl("^C19", v)) return(paste0(ref[[sub("^C19", "", part(v, 1))]], " ... ", c19[[part(v, 2)]]))
  if (grepl("^CostsSelf_", v)) return(paste0("Costs (material, psychological or general) for oneself to ",
                                             act[[part(v, 2)]], " in the scenario (0 = very low, 100 = very high)"))
  if (grepl("^MeasuresSelf_", v)) return(paste0("Own willingness to ", act[[part(v, 2)]],
                                                " in the scenario ", scale100))
  if (grepl("^Measures", v)) return(paste0("Perceived willingness of ", ref_obj[[sub("^Measures", "", part(v, 1))]],
                                           " to ", act[[part(v, 2)]], " ", scale100))
  if (grepl("^ChangeMore", v)) return(paste0("Own willingness to ", act[[part(v, 2)]], " if ",
                                             ref_obj[[sub("^ChangeMore", "", part(v, 1))]],
                                             " showed noticeably more willingness than assumed ", scale100))
  if (grepl("^ChangeLess", v)) return(paste0("Own willingness to ", act[[part(v, 2)]], " if ",
                                             ref_obj[[sub("^ChangeLess", "", part(v, 1))]],
                                             " showed noticeably less willingness than assumed ", scale100))
  if (grepl("^group_", v)) {
    return(paste0("Response profile in the scenario ", part(v, 2), " - ", part(v, 3),
                  " at the classification threshold of ", sub("^s", "", part(v, 4)), " points: ",
                  "pos-inf = Conformers, no-inf = Individualists, neg-inf = Rationalists, ",
                  "pos-neg = Overprotectors, neg-pos = Risk-Takers; empty = not classified ",
                  "(no answers for this reference group)"))
  }
  stop("public_column_label: no label for ", v, call. = FALSE)
}

# The public dataset as a data frame. `data` is fixed_other_complete_data,
# `classified_file` cleaned_data/classified.csv (target export_shiny_data; the
# same rows in the same order).
public_dataset <- function(data, classified_file, seed = 20112024) {
  kept <- grep(public_kept_pattern, names(data), value = TRUE)
  dropped <- setdiff(names(data), kept)
  if (!setequal(dropped, public_dropped_columns$column) || length(intersect(kept, public_dropped_columns$column)) > 0) {
    stop("public_dataset: columns neither kept nor listed in public_dropped_columns: ",
         paste(setdiff(dropped, public_dropped_columns$column), collapse = ", "), call. = FALSE)
  }
  classified <- readr::read_csv(classified_file, show_col_types = FALSE)
  groups <- grep("^group_.*_s[0-9]+$", names(classified), value = TRUE)
  if (nrow(classified) != nrow(data) || length(groups) != 12 * 11) {
    stop("public_dataset: classified data do not match (rows or profile columns)", call. = FALSE)
  }
  if (any(data$AgeCurrent < min(public_age_breaks), na.rm = TRUE)) {
    stop("public_dataset: age below the lowest age group", call. = FALSE)
  }
  out <- data[kept]
  out$Job <- ifelse(is.na(out$Job) | out$Job %in% names(public_job_groups), out$Job, "Other")
  out <- tibble::add_column(
    out,
    AgeGroup = as.character(cut(data$AgeCurrent, breaks = public_age_breaks, right = FALSE,
                                labels = public_age_groups)),
    .after = "Gender"
  )
  out <- dplyr::relocate(out, "Job", .after = "State")
  out <- dplyr::bind_cols(out, classified[groups])
  set.seed(seed)
  out <- tibble::add_column(out, public_id = sample.int(nrow(out)), .before = 1)
  out[order(out$public_id), ]
}

# Codebook: variable, label, type (factor, character, numeric, integer), values
# (factor: all levels in their order, separated by " | "; character: the values
# that occur; numeric and integer: the observed range) and the number missing
public_codebook <- function(public) {
  tibble::tibble(
    variable = names(public),
    label = vapply(names(public), public_column_label, character(1), USE.NAMES = FALSE),
    type = vapply(public, function(x) if (is.factor(x)) "factor" else if (is.integer(x)) "integer"
                  else if (is.numeric(x)) "numeric" else "character", character(1), USE.NAMES = FALSE),
    values = vapply(public, function(x) {
      if (is.factor(x)) paste(levels(x), collapse = " | ")
      else if (is.numeric(x)) paste0(min(x, na.rm = TRUE), "-", max(x, na.rm = TRUE))
      else paste(sort(unique(x[!is.na(x)])), collapse = " | ")
    }, character(1), USE.NAMES = FALSE),
    n_missing = vapply(public, function(x) sum(is.na(x)), integer(1), USE.NAMES = FALSE)
  )
}

# Writes the public dataset and its codebook (UTF-8, missing values empty);
# returns both paths. Stops if a text column could hold free text (more than
# 20 different values).
write_public_dataset <- function(data, classified_file, data_file, codebook_file) {
  public <- public_dataset(data, classified_file)
  wide <- names(public)[vapply(public, function(x) !is.numeric(x) && length(unique(x)) > 21, logical(1))]
  if (length(wide) > 0) {
    stop("write_public_dataset: possible free text in ", paste(wide, collapse = ", "), call. = FALSE)
  }
  for (f in c(data_file, codebook_file)) dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(public, data_file, na = "")
  readr::write_csv(public_codebook(public), codebook_file, na = "")
  c(data_file, codebook_file)
}

# Public-data mode: fixed_other_complete_data rebuilt from the public dataset.
# Factors get their levels back from the codebook (so the numeric codes the
# analyses use are the same), `id` is the public number, AgexGenderQuota is
# rebuilt from Gender and AgeGroup, and the other columns the public dataset
# leaves out are added as missing so that the code written for the full data
# runs unchanged (every target that uses one of them is skipped).
read_public_data <- function(data_file, codebook_file) {
  cb <- readr::read_csv(codebook_file, col_types = readr::cols(.default = "c"))
  d <- readr::read_csv(data_file, col_types = readr::cols(.default = "c"), na = "")
  if (!identical(names(d), cb$variable)) {
    stop("read_public_data: the columns of ", data_file, " do not match ", codebook_file, call. = FALSE)
  }
  for (i in seq_len(nrow(cb))) {
    v <- cb$variable[i]
    d[[v]] <- switch(cb$type[i],
      factor = {
        lv <- strsplit(cb$values[i], " | ", fixed = TRUE)[[1]]
        bad <- setdiff(unique(d[[v]][!is.na(d[[v]])]), lv)
        if (length(bad) > 0) stop("read_public_data: ", v, " has values outside the codebook", call. = FALSE)
        factor(d[[v]], levels = lv)
      },
      numeric = as.numeric(d[[v]]),
      integer = as.integer(d[[v]]),
      d[[v]]
    )
  }
  # The profiles are classified again from the items (public_profile_check()
  # compares them with these columns)
  d <- d[!grepl("^group_", names(d))]
  d$id <- d$public_id
  sex <- dplyr::case_when(d$Gender == "weiblich" ~ "f", d$Gender == "männlich" ~ "m")
  d$AgexGenderQuota <- ifelse(is.na(sex) | is.na(d$AgeGroup), NA_character_,
                              paste0(sex, sub("-", "", d$AgeGroup, fixed = TRUE)))
  for (v in setdiff(public_dropped_columns$column, names(d))) d[[v]] <- NA_character_
  d
}

# Public-data mode: a stand-in for a target that needs a column the public
# dataset leaves out. Same name; returns NULL with a message saying why.
public_mode_skip <- function(name, needs) {
  targets::tar_target_raw(name, substitute(public_mode_skipped(n, v), list(n = name, v = needs)))
}

public_mode_skipped <- function(name, needs) {
  message("Public-data mode: ", name, " skipped; it needs ", paste(needs, collapse = ", "),
          ", which the public dataset leaves out")
  NULL
}

# Public-data mode: the profiles classified from the public items must equal the
# profiles in the public dataset (same rows, same order). Returns the number of
# profile values compared.
public_profile_check <- function(classified_file, data_file) {
  re <- readr::read_csv(classified_file, show_col_types = FALSE)
  pub <- readr::read_csv(data_file, col_types = readr::cols(.default = "c"), na = "")
  groups <- grep("^group_.*_s[0-9]+$", names(pub), value = TRUE)
  same <- vapply(groups, function(g) identical(as.character(re[[g]]), pub[[g]]), logical(1))
  if (!all(same)) {
    stop("public_profile_check: recomputed profiles differ from the public dataset in ",
         paste(groups[!same], collapse = ", "), call. = FALSE)
  }
  message("Public-data mode: the profiles classified from the items equal the profiles in the public dataset (",
          length(groups), " columns)")
  length(groups) * nrow(pub)
}
