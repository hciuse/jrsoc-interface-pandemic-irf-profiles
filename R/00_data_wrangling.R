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
fix_other <- function(data) {
  data <- data %>% merge_job_other()
  data <- data %>% create_job_column()
  
  data <- data %>%
    mutate(
      State = case_when(
        State_other == "Hagen Nordrhein Westfalen " ~ "Nordrhein-Westfalen",
        State_other == "niedersachsen " ~ "Niedersachsen",
        State_other == "Lübeck " ~ "Schleswig-Holstein",
        State_other == "Brandenburg " ~ "Brandenburg",
        State_other == "4545 " ~ "Nordrhein-Westfalen",
        State_other == "45454 " ~ "Nordrhein-Westfalen",
        TRUE ~ State  # Keep the original State if no match in State_other
      ),
      Gender = case_when(
        Gender_other == "18" ~ "Ich möchte nicht antworten",
        Gender_other == "24" ~ "Ich möchte nicht antworten",
        Gender_other == "25" ~ "Ich möchte nicht antworten",
        Gender_other == "52" ~ "Ich möchte nicht antworten",
        Gender_other == "Ffkd" ~ "Ich möchte nicht antworten",
        Gender_other == "Transgender " ~ "Ich möchte nicht antworten",
        TRUE ~ Gender  # Keep the original Gender if no match in Gender_other
      ),
      EducationGeneral = 
        case_when(
          EducationGeneral_other == "Abitur" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Abitur " ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "ausbildung" ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "Bachelor" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Bachelor " ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "berufschule" ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "Berufsschule " ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "Berufsfachschule " ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "Dipl. Ing. Architekt" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Master" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Uni" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Uni, Bachelor " ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Universität" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Abschluss nach 10 Jahren" ~ "Realschule/Mittlere Reife/Mittlerer Schulabschluss (MSA)/Polytechnische Oberschule (POS)",
          EducationGeneral_other == "Bachealor Degree" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "Berufsabschluß" ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "berufsfachschule" ~ "Ich möchte nicht antworten",
          EducationGeneral_other == "Sonderschule " ~ "Abschluss nach höchstens 7 Jahren Schulbesuch",
          EducationGeneral_other == "Staatsexamen " ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          EducationGeneral_other == "studium" ~ "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
          TRUE ~ EducationGeneral
        ),
      EducationVocational =
        case_when(
          EducationVocational_other == "3D-Artist Zertificat" ~ "Fachschule, z.B. Meister-, Technikerschule, Berufs- oder Fachakademie",
          EducationVocational_other == "Abitur" ~ "Ich möchte nicht antworten",
          EducationVocational_other == "Anlehrzeit " ~ "Lehre, also beruflich-betriebliche Ausbildung",
          EducationVocational_other == "Ausbildung als Bei Köchin " ~ "Ausbildung an Berufsfachschule, Handelsschule, also beruflich-schulische Ausbildung",
          EducationVocational_other == "Bachelor " ~ "Universität oder Hochschule",
          EducationVocational_other == "Angelernte Kraft " ~ "Lehre, also beruflich-betriebliche Ausbildung",
          EducationVocational_other == "Berufsausbildung " ~ "Lehre, also beruflich-betriebliche Ausbildung",
          EducationVocational_other == "Gastronomie " ~ "Ausbildung an Berufsfachschule, Handelsschule, also beruflich-schulische Ausbildung",
          EducationVocational_other == "Volontariat" ~ "(noch) keinen Abschluss",
          TRUE ~ EducationVocational
        )
    )
  return(data)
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
