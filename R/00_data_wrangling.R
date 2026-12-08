## Data Wrangling ----

# merge datasets ----

# merge datasets and rename ids
merge_datasets <- function(data1, data2) {
  data <- data1 %>% full_join(data2, by = intersect(names(data1), names(data2)))
  data$id <- seq_len(nrow(data))
  return(data)
}

# extract Job_other ----

extract_job_other <- function(data) {
  data <- data %>%
    # Select relevant columns
    select(id, starts_with("Job")) %>%
    # Filter rows where all job columns except Job_other are "Nicht Gewählt and Job_other is not NA"
    filter(if_all(
      starts_with("Job") & !matches("Job_other"),
      ~ .x == "Nicht Gewählt"
    ),!is.na(Job_other))
  write.csv(data, here("data", "job_other.csv"), row.names = FALSE)
}

# extract timing info ----

extract_timing <- function(data) {
  data <- data %>% select(
    id,
    Timediff,
    Speeder,
    Gesamtzeit,
    starts_with("Gruppenzeit"),
    starts_with("Fragenzeit")
  )
  return(data)
}

# get complete data ----
# keep only complete answers that did not fail the attention checks and remove timing data
# also remove data from participants that had either a single household or were jobless/pensioner

get_complete_data <- function(data) {
  colnames(data)[colnames(data) == "MeasuresSelf_Distance"] <- "MeasuresSelf_Distancing" # rename column
  
  data <- data %>%  filter(lastpage == 9, AttCheckScen1 == "20 %" &
                AttCheckScen2 == "90 %") %>% select(
                  -Timediff,
                  -Speeder,
                  -Gesamtzeit,
                  -starts_with("Gruppenzeit"),
                  -starts_with("Fragenzeit")
                )
  
  household_cols <- names(data) %>%
    str_subset("^(C19Household_|MeasuresHousehold_|ChangeMoreHousehold_|ChangeLessHousehold_)")
  work_cols <- names(data) %>%
    str_subset("^(C19Work_|MeasuresWork_|ChangeMoreWork_|ChangeLessWork_)")
  
  data <- data %>%
    mutate(across(
      all_of(household_cols),
      ~ if_else(!is.na(HouseholdSize) & HouseholdSize < 2, NA, .x)
    ))
  data <- data %>% 
    mutate(across(
      all_of(work_cols),
      ~ if_else(Job_JobLess == "Ja" | Job_Pensioner == "Ja", NA, .x)
    ))
  return(data)
}

# this unfortunately bricks the Limesurvey generated labels,
# so we will keep these columns even if they are unnecessary

#select all columns except for submitdate, startlanguage, seed, startdate, datestamp, ID and Timestamp1
# core_data <- function(data) {
# data <- data %>% select(-submitdate, -startlanguage, -seed, -startdate, -datestamp, -ID, -Timestamp1)
# }

## Job ----

merge_job_other <- function(data) {
  cat_jobs <- read.csv(here("data", "categorized_jobs.csv"))
  job_cols <- grep("^Job_", names(data), value = TRUE)
  data <- data %>%
    left_join(cat_jobs, by = "id", suffix = c("", "_updated")) %>%
    mutate(across(all_of(job_cols), ~ coalesce(get(paste0(cur_column(), "_updated")), .))) %>%
    select(-ends_with("_updated"))  # Remove the temporary "_updated" columns
  return(data)
}

create_job_column <- function(data) {
  data$Job <- NA
  # Get all job column names
  job_cols <- grep("^Job_", names(data), value = TRUE)
  
  # For each row in the data
  for (i in 1:nrow(data)) {
    # Check each job column
    for (col in job_cols) {
      # If the value is "Ja"
      if (!is.na(data[i, col]) && data[i, col] == "Ja") {
        # Extract job name from column name (remove "Job_" prefix)
        job_name <- sub("^Job_", "", col)
        # Assign job name to the Job column
        data$Job[i] <- job_name
        break  # Move to next row once we find a "Ja"
      }
    }
    
    # If no "Ja" found but there's a value in Job_other, use that
    if (is.na(data$Job[i]) && !is.na(data$Job_other[i])) {
      data$Job[i] <- data$Job_other[i]
    }
  }
  
  return(data)
}

# add correct answers to original column if people used _other ----
# The free-text "_other" answers are recoded without any answer written into
# this file (the code is public, the answers are not):
# - State: an answer that names a federal state (case, spaces and hyphens
#   ignored; the longest matching name wins) gives that state;
# - Gender: any free-text gender answer counts as "Ich möchte nicht antworten";
# - EducationGeneral, EducationVocational: recoded with the lookup file
#   data/other_answers_education.csv (columns variable, answer, recode). It holds
#   the verbatim answers and is not shared, like the raw data.
# Every other answer keeps the main answer, as before.
fix_other <- function(data) {
  data <- data %>% merge_job_other()
  data <- data %>% create_job_column()
  recode_other_answers(data, here("data", "other_answers_education.csv"))
}

federal_states <- c(
  "Baden-Württemberg", "Bayern", "Berlin", "Brandenburg", "Bremen", "Hamburg",
  "Hessen", "Mecklenburg-Vorpommern", "Niedersachsen", "Nordrhein-Westfalen",
  "Rheinland-Pfalz", "Saarland", "Sachsen", "Sachsen-Anhalt", "Schleswig-Holstein",
  "Thüringen"
)

# The federal state named in a free-text answer, NA if none
state_from_text <- function(x) {
  norm <- function(s) paste0(" ", trimws(gsub("[^[:alpha:]]+", " ", tolower(s))), " ")
  keys <- norm(federal_states)
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    hit <- which(vapply(keys, function(k) grepl(k, norm(s), fixed = TRUE), logical(1)))
    if (length(hit) == 0) NA_character_ else federal_states[hit[which.max(nchar(keys[hit]))]]
  }, character(1), USE.NAMES = FALSE)
}

recode_other_answers <- function(data, education_lookup_file) {
  if (!file.exists(education_lookup_file)) {
    stop("recode_other_answers: ", education_lookup_file, " is missing (not shared; ",
         "needed only to rebuild the cleaned data from the raw export)", call. = FALSE)
  }
  lookup <- utils::read.csv(education_lookup_file, stringsAsFactors = FALSE,
                            strip.white = FALSE, fileEncoding = "UTF-8")
  from_lookup <- function(main, other, variable) {
    l <- lookup[lookup$variable == variable, ]
    rec <- l$recode[match(other, l$answer)]
    out <- as.character(main)
    out[!is.na(rec)] <- rec[!is.na(rec)]
    out
  }
  state_other <- state_from_text(data$State_other)
  gender_other <- !is.na(data$Gender_other) & trimws(data$Gender_other) != ""
  data %>%
    mutate(
      State = if_else(is.na(state_other), as.character(State), state_other),
      Gender = if_else(gender_other, "Ich möchte nicht antworten", as.character(Gender)),
      EducationGeneral = from_lookup(EducationGeneral, EducationGeneral_other, "EducationGeneral"),
      EducationVocational = from_lookup(EducationVocational, EducationVocational_other, "EducationVocational")
    )
}

## save data ----

save_data <- function(timing_data, raw_complete_data, fixed_other_complete_data) {

  # Check if files already exist
  timing_data_file <- here("data", "timing_data.rds")
  raw_data_file <- here("data", "raw_complete_data.rds")
  cleaned_data_file <- here("cleaned_data", "fixed_other_complete_data.rds")
  
  if (!file.exists(timing_data_file) || !file.exists(raw_data_file) || !file.exists(cleaned_data_file)) {
    # Save RDS files
    saveRDS(timing_data, timing_data_file)
    saveRDS(raw_complete_data, raw_data_file)
    
    # Create new folder to save cleaned data if it does not exist
    if (!dir.exists(here("cleaned_data"))) {
      dir.create(here("cleaned_data"))
    }
    saveRDS(fixed_other_complete_data, cleaned_data_file)
    
    # Save CSV files
    write.csv(timing_data, here("data", "timing_data.csv"), row.names = FALSE)
    write.csv(raw_complete_data, here("data", "raw_complete_data.csv"), row.names = FALSE)
    write.csv(fixed_other_complete_data, here("cleaned_data", "fixed_other_complete_data.csv"), row.names = FALSE)
  } else {
    message("Files already exist. Skipping save operation.")
  }
}
