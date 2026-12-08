# HELPER FUNCTIONS ----
# add functions here that should be generally available to all functions

# Export a plot
export_plot <- function(plot, name, plots_dir = "./plots/", width, height, res, subfolder = NULL) {
  # create directory if it doesn't exist
  if (!is.null(subfolder)) {
    plots_dir <- file.path(plots_dir, subfolder)
  }
  
  if (!dir.exists(plots_dir)) {
    dir.create(plots_dir, recursive = TRUE)
  }
  # create and export image file from plot
  png(filename = paste0(plots_dir, "/", name, ".png"), width = width, height = height, res = res)
  plot(plot)
  dev.off()
}

# Export a plot for print
export_plot_print <- function(plot, name, width, height, is_appendix = FALSE, subfolder = NULL) {
  plots_dir <- ifelse(is_appendix, "./plots/print/appendix/", "./plots/print/")
  export_plot(plot, name, plots_dir, width, height, 300, subfolder)
}

# Export a plot for presentation
export_plot_presentation <- function(plot, name, width, height, is_appendix = FALSE, subfolder = NULL) {
  plots_dir <- ifelse(is_appendix, "./plots/presentation/appendix/", "./plots/presentation/")
  export_plot(plot, name, plots_dir, round(width/2/10, 0)*10, round(height/2/10, 0)*10, 150, subfolder)
}

# Export a plot for web
export_plot_web <- function(plot, name, width, height, is_appendix = FALSE, subfolder = NULL) {
  plots_dir <- ifelse(is_appendix, "./plots/web/appendix/", "./plots/web/")
  export_plot(plot, name, plots_dir, round(width/4/10, 0)*10, round(height/4/10, 0)*10, 72, subfolder)
}

# Export plots
export_plots <- function(plot, name, width, height, is_appendix = FALSE, subfolder = NULL) {
  export_plot_print(plot, name, width, height, is_appendix, subfolder)
  export_plot_presentation(plot, name, width, height, is_appendix, subfolder)
  export_plot_web(plot, name, width, height, is_appendix, subfolder)
}

# Descriptive statistics ----

## Gender, Age, State, Education, High contact job, Media consumption, LeftRight, RuralUrban, Trust in institutions, C19 ----

generate_descr_stats <- function(data) {
  selected_data <- data %>% select(
    Gender,
    AgeCurrent,
    State,
    EducationGeneral,
    EducationVocational,
    Job,
    HiContactJob,
    starts_with("Media"),
    LeftRight_LeftRight,
    RuralUrban_RuralUrban,
    starts_with("Trust"),
    starts_with("C19")
  )
  
  # Wrap dfSummary in tryCatch to handle problematic columns gracefully
  tryCatch({
    summary <- suppressWarnings(summarytools::dfSummary(selected_data))
    return(summary)
  }, error = function(e) {
    warning("dfSummary failed: ", e$message, ". Attempting with reduced columns.")
    # Try with only numeric/character columns, excluding factors with many levels
    safe_data <- selected_data %>%
      select(where(~ !is.factor(.x) || nlevels(.x) < 50))
    summary <- suppressWarnings(summarytools::dfSummary(safe_data))
    return(summary)
  })
}

# Function to create age distribution plot
plot_age_distribution <- function(data, by_gender = TRUE) {
  if (by_gender && "Gender" %in% colnames(data)) {
    p <- ggplot(data, aes(x = AgeCurrent, fill = Gender)) +
      geom_histogram(binwidth = 5, position = "dodge", color = "black", alpha = 0.8) +
      labs(title = "Age Distribution by Gender", x = "Age", y = "Count") +
      scale_fill_viridis(discrete = TRUE, option = "D") +
      theme_minimal() +
      theme(legend.position = "bottom")
  } else {
    p <- ggplot(data, aes(x = AgeCurrent)) +
      geom_histogram(binwidth = 5, fill = "#440154", color = "black", alpha = 0.8) +
      labs(title = "Age Distribution", x = "Age", y = "Count") +
      theme_minimal()
  }
  
  return(p)
}

# Function to create job distribution plot
plot_job_distribution <- function(data, top_n = 10) {
  job_counts <- data %>% 
    count(Job) %>% 
    arrange(desc(n)) %>%
    slice_head(n = top_n)
  
  p <- ggplot(job_counts, aes(x = reorder(Job, n), y = n)) +
    geom_bar(stat = "identity", fill = "#1F77B4") +  # Default blue color
    coord_flip() +
    labs(title = paste0("Top ", top_n, " Job Categories"), x = "", y = "Count") +
    theme_minimal()
  
  return(p)
}

# Function to create political orientation (Left-Right) distribution plot
plot_political_orientation <- function(data, by_gender = FALSE) {
  if (by_gender && "Gender" %in% colnames(data)) {
    p <- ggplot(data, aes(x = as.factor(LeftRight_LeftRight), fill = Gender)) +
      geom_bar(position = "dodge") +
      scale_fill_viridis(discrete = TRUE, option = "D") +
      labs(title = "Political Orientation by Gender", 
           x = "Left (1) to Right (10)", 
           y = "Count") +
      theme_minimal() +
      theme(legend.position = "bottom")
  } else {
    p <- ggplot(data, aes(x = as.factor(LeftRight_LeftRight))) +
      geom_bar(fill = "#1F77B4") +  # Default blue color
      labs(title = "Political Orientation Distribution", 
           x = "Left (1) to Right (10)", 
           y = "Count") +
      theme_minimal()
  }
  
  return(p)
}

# Function to create Rural-Urban distribution plot
plot_rural_urban <- function(data) {
  p <- ggplot(data, aes(x = as.factor(RuralUrban_RuralUrban))) +
    geom_bar(fill = "#1F77B4") +  # Default blue color
    labs(title = "Rural-Urban Distribution", 
         x = "Rural (1) to Urban (10)", 
         y = "Count") +
    theme_minimal()
  
  return(p)
}

# Function to create household size distribution
plot_household_size <- function(data) {
  # Filter out NA values
  filtered_data <- data %>% 
    filter(!is.na(HouseholdSize))
  
  p <- ggplot(filtered_data, aes(x = as.factor(HouseholdSize))) +
    geom_bar(fill = "#1F77B4") +  # Default blue color
    labs(title = "Household Size Distribution (only for a small subset of the data)", 
         x = "Household Size", 
         y = "Count") +
    theme_minimal()
  
  return(p)
}

plot_descriptives <- function(data,
                              export = FALSE,
                              name = "Descriptive_Plots",
                              width = 2400,
                              height = 1200,
                              is_appendix = FALSE) {
  p1 <- plot_age_distribution(data)
  p2 <- plot_job_distribution(data)
  p3 <- plot_political_orientation(data)
  p4 <- plot_rural_urban(data)
  p5 <- plot_household_size(data)
  
  # Export all plots if requested
  if (export) {
    export_plots(p1, paste0(name, "_Age"), width, height, is_appendix, "descriptive")
    export_plots(p2, paste0(name, "_Job"), width, height, is_appendix, "descriptive")
    export_plots(p3, paste0(name, "_Politics"), width, height, is_appendix, "descriptive")
    export_plots(p4, paste0(name, "_RuralUrban"), width, height, is_appendix, "descriptive")
    export_plots(p5, paste0(name, "_Household"), width, height, is_appendix, "descriptive")
  }
  
  # Return a list of all plot objects
  return(
    list(
      age_distribution = p1,
      job_distribution = p2,
      political_orientation = p3,
      rural_urban = p4,
      household_size = p5
    )
  )
}

plot_c19 <- function(data,
                     export = FALSE,
                     name = "C19_Responses",
                     width = 2400,
                     height = 1200,
                     is_appendix = FALSE) {
  # Define response levels
  response_levels <- c(
    "stimme gar nicht zu",
    "stimme weitgehend nicht zu",
    "stimme eher nicht zu",
    "stimme eher zu",
    "stimme weitgehend zu",
    "stimme voll und ganz zu"
  )
  
  # Create translation mapping
  response_translations <- c(
    "stimme gar nicht zu" = "Strongly disagree",
    "stimme weitgehend nicht zu" = "Mostly disagree",
    "stimme eher nicht zu" = "Somewhat disagree", 
    "stimme eher zu" = "Somewhat agree",
    "stimme weitgehend zu" = "Mostly agree",
    "stimme voll und ganz zu" = "Strongly agree"
  )
  
  # Process the data
  long_data <- data  %>% 
    # Only use the survey response columns
    select(starts_with("C19")) %>%
    # Convert to long format
    pivot_longer(
      cols = everything(),
      names_to = "variable",
      values_to = "response"
    ) %>%
    # Extract context and topic
    mutate(
      context = case_when(
        startsWith(variable, "C19Self_") ~ "Self",
        startsWith(variable, "C19Household_") ~ "Household",
        startsWith(variable, "C19Friends_") ~ "Friends",
        startsWith(variable, "C19Work_") ~ "Work", 
        startsWith(variable, "C19Country_") ~ "Country",
        TRUE ~ "Other"
      ),
      topic = case_when(
        endsWith(variable, "Risk") ~ "Risk",
        endsWith(variable, "Mask") ~ "Mask",
        endsWith(variable, "Measures") ~ "Measures",
        endsWith(variable, "Comm") ~ "Communication",
        TRUE ~ "Other"
      ),
      # Translate responses to English
      response_en = factor(
        response_translations[as.character(response)],
        levels = response_translations[response_levels],
        ordered = TRUE
      ),
      # Create ordered factors for better visualization
      context_ordered = factor(context, 
                               levels = c("Self", "Household", "Friends", "Work", "Country"),
                               ordered = TRUE),
      topic_ordered = factor(topic,
                             levels = c("Risk", "Mask", "Measures", "Communication"),
                             ordered = TRUE)
    ) %>%
    # Remove NA responses
    filter(!is.na(response))
  
  # Calculate percentages for each context-topic combination
  percentage_data <- long_data %>%
    group_by(context_ordered, topic_ordered) %>%
    count(response_en) %>%
    mutate(percentage = n / sum(n) * 100) %>%
    ungroup()
  
  # Create a stacked bar chart with context facets showing percentages
  p <- ggplot(
    percentage_data, 
    aes(x = topic_ordered, y = percentage, fill = response_en)
  ) +
    geom_col(position = "stack") +
    facet_wrap(~ context_ordered, ncol = 3) +
    # Use a colorblind-friendly palette
    scale_fill_viridis_d(option = "viridis", direction = -1) +
    # Format y-axis as percentages
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    labs(
      title = "COVID-19 Survey Responses",
      subtitle = "Percentage distribution of agreement levels by context and topic",
      x = "Topic",
      y = "Percentage",
      fill = "Response Level"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      panel.spacing = unit(1, "lines")
    )
  
  # Use the existing export_plots function if requested
  if (export) {
    export_plots(p, name, width, height, is_appendix, "descriptive")
  }
  
  return(p)
}

plot_education_data <- function(data,
                                export = FALSE,
                                name = "education_distribution",
                                width = 2400,
                                height = 1200,
                                is_appendix = FALSE) {
  # Create a mapping dataframe instead of using factor directly
  education_mapping <- data.frame(
    EducationGeneral = c(
      "(noch) keinen Abschluss",
      "Abschluss nach höchstens 7 Jahren Schulbesuch",
      "Haupt-/Volksschule",
      "Realschule/Mittlere Reife/Mittlerer Schulabschluss (MSA)/Polytechnische Oberschule (POS)",
      "Abitur, allgemeine oder fachgebundene Hochschulreife, erweiterte Oberschule (EOS), Fachhochschulreife/Fachoberschule",
      "Ich möchte nicht antworten"
    ),
    education_short = c(
      "No Qualification",
      "Max. 7 Years Education",
      "Basic School",
      "Middle School/POS",
      "High School/Abitur",
      "No Answer"
    )
  )
  
  # Join the mapping to the data
  data_with_short <- data %>%
    left_join(education_mapping, by = "EducationGeneral")
  
  
  # Count frequencies
  edu_summary <- data_with_short %>%
    count(education_short) %>%
    mutate(percentage = n / sum(n) * 100)
  
  # Create a colorblind-friendly palette using viridis
  # Creating a named vector of colors from the viridis palette
  n_categories <- nrow(edu_summary)
  viridis_colors <- viridis::viridis(n_categories, option = "plasma")
  names(viridis_colors) <- edu_summary$education_short
  
  # "No Answer" should be gray
  if ("No Answer" %in% edu_summary$education_short) {
    viridis_colors["No Answer"] <- "#CCCCCC"
  }
  
  # Create the plot
  p <- ggplot(edu_summary,
              aes(x = education_short, y = percentage, fill = education_short)) +
    geom_bar(stat = "identity", width = 0.7) +
    geom_text(
      aes(
        label = sprintf("%.1f%%", percentage),
        # Use black text placed above the bar for small percentages
        color = ifelse(percentage < 5, "outside", "inside"),
        y = ifelse(percentage < 5, percentage + 1, percentage)
      ),
      # Adjust this value as needed
      position = position_stack(vjust = 0.5),
      hjust = ifelse(edu_summary$percentage < 5, 0.5, 0.5),
      vjust = ifelse(edu_summary$percentage < 5, -0.2, 0.5),
      # Negative value moves text up
      fontface = "bold",
      size = 4
    ) +
    labs(
      title = "Distribution of Educational Qualifications",
      subtitle = "German Education System",
      x = "Education Level",
      y = "Percentage (%)",
      caption = paste0("Data from survey sample (n=", nrow(data), ")")
    ) +
    scale_fill_manual(values = viridis_colors) +
    scale_color_manual(values = c("outside" = "black", "inside" = "white"),
                       guide = "none") +
    theme_minimal() +
    theme(
      plot.title = element_text(
        size = 16,
        face = "bold",
        hjust = 0.5
      ),
      plot.subtitle = element_text(size = 12, hjust = 0.5),
      axis.title = element_text(size = 12),
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        size = 10
      ),
      legend.position = "none"
    )
  
  # Use the existing export_plots function if requested
  if (export) {
    export_plots(p, name, width, height, is_appendix, "descriptive")
  }
  
  # Return the plot object
  return(p)
}

plot_media_data <- function(data,
                            export = FALSE,
                            name = "media_usage_distribution",
                            width = 2400,
                            height = 1200,
                            is_appendix = FALSE) {
  # Define agreement levels in German and their translations
  agreement_mapping <- data.frame(
    german = c(
      "Stimme überhaupt nicht zu",
      "Stimme weitgehend nicht zu",
      "Stimme eher nicht zu",
      "Stimme eher zu",
      "Stimme weitgehend zu",
      "Stimme voll und ganz zu"
    ),
    english = c(
      "Strongly Disagree",
      "Mostly Disagree",
      "Somewhat Disagree",
      "Somewhat Agree",
      "Mostly Agree",
      "Strongly Agree"
    ),
    order = 1:6
  )
  
  # Define frequency levels and their order
  frequency_mapping <- data.frame(
    german = c(
      "mehrmals täglich",
      "täglich",
      "mehrmals pro Woche",
      "einmal pro Woche",
      "mehrmals pro Monat oder seltener"
    ),
    english = c(
      "Multiple Times Daily",
      "Daily",
      "Multiple Times Weekly",
      "Once Weekly",
      "Monthly or Less"
    ),
    order = 5:1
  )
  
  # Define media types and their readable names
  media_types <- c(
    "MediaUsage_Newspaper" = "Newspapers",
    "MediaUsage_Magazines" = "Magazines",
    "MediaUsage_PubSB" = "Public Broadcasting",
    "MediaUsage_PrivSB" = "Private Broadcasting",
    "MediaUsage_Blogs" = "Blogs",
    "MediaUsage_FB" = "Facebook",
    "MediaUsage_Insta" = "Instagram",
    "MediaUsage_Twitter" = "Twitter",
    "MediaUsage_TikTok" = "TikTok",
    "MediaUsage_YouTube" = "YouTube",
    "MediaUsage_Podcasts" = "Podcasts"
  )
  
  # Traditional vs New Media frequency analysis
  trad_new_freq <- data %>%
    select(MediaFrequency_Trad, MediaFrequency_New) %>%
    gather(key = "media_type", value = "frequency") %>%
    mutate(
      media_type = ifelse(
        media_type == "MediaFrequency_Trad",
        "Traditional Media",
        "New Media"
      ),
      frequency_english = frequency_mapping$english[match(frequency, frequency_mapping$german)],
      frequency_order = frequency_mapping$order[match(frequency, frequency_mapping$german)]
    )
  
  # Create a colorblind-friendly palette for frequencies
  # Using the viridis palette which is perceptually uniform and colorblind-friendly
  
  # Plot 1: Traditional vs New Media frequency
  p1 <- ggplot(trad_new_freq, aes(
    x = media_type,
    fill = factor(frequency_english, levels = frequency_mapping$english[order(frequency_mapping$order, decreasing = TRUE)])
  )) +
    geom_bar(position = "fill", width = 0.7) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_viridis_d(option = "plasma", direction = -1) +  # Colorblind-friendly palette
    labs(
      title = "Frequency of Media Usage",
      subtitle = "Traditional vs. New Media",
      x = "Media Type",
      y = "Percentage",
      fill = "Frequency"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(
        size = 16,
        face = "bold",
        hjust = 0.5
      ),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      axis.title = element_text(size = 12),
      legend.title = element_text(size = 12),
      legend.position = "right"
    )
  
  # Prepare data for media usage preferences
  media_usage <- data %>%
    select(starts_with("MediaUsage_")) %>%
    gather(key = "media_type", value = "agreement") %>%
    mutate(
      media_name = media_types[media_type],
      agreement_english = agreement_mapping$english[match(agreement, agreement_mapping$german)],
      agreement_order = agreement_mapping$order[match(agreement, agreement_mapping$german)]
    ) %>%
    filter(!is.na(agreement_english))
  
  # Define groups for media types
  media_usage <- media_usage %>%
    mutate(media_group = case_when(
      media_type %in% c(
        "MediaUsage_Newspaper",
        "MediaUsage_Magazines",
        "MediaUsage_PubSB",
        "MediaUsage_PrivSB"
      ) ~ "Traditional",
      TRUE ~ "New"
    ))
  
  # Plot 2: Media usage agreement by media type
  p2 <- ggplot(media_usage, aes(
    x = reorder(
      media_name,
      agreement_order,
      FUN = function(x)
        sum(x >= 4)
    ),
    fill = factor(agreement_english, levels = agreement_mapping$english)
  )) +
    geom_bar(position = "fill", width = 0.7) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_viridis_d(option = "plasma") +  # Another colorblind-friendly palette
    labs(
      title = "Media Usage Agreement Levels",
      subtitle = "By Media Type",
      x = "Media Type",
      y = "Percentage",
      fill = "Agreement Level"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(
        size = 16,
        face = "bold",
        hjust = 0.5
      ),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      axis.title = element_text(size = 12),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.title = element_text(size = 12),
      legend.position = "right"
    )
  
  # Plot 3: Agreement levels by media group (Traditional vs New)
  p3 <- ggplot(media_usage, aes(
    x = media_group,
    fill = factor(agreement_english, levels = agreement_mapping$english)
  )) +
    geom_bar(position = "fill", width = 0.7) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_viridis_d(option = "plasma") +  # Consistent with plot 2
    labs(
      title = "Media Usage Agreement Levels",
      subtitle = "Traditional vs. New Media",
      x = "Media Group",
      y = "Percentage",
      fill = "Agreement Level"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(
        size = 16,
        face = "bold",
        hjust = 0.5
      ),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      axis.title = element_text(size = 12),
      legend.title = element_text(size = 12),
      legend.position = "right"
    )
  
  # Export function rewritten to include p1, p2, and p3
  if (export) {
    export_plots(p1,
                 paste0(name, "_frequency"),
                 width,
                 height,
                 is_appendix,
                 "descriptive")
    export_plots(p2,
                 paste0(name, "_media_type"),
                 width,
                 height,
                 is_appendix,
                 "descriptive")
    export_plots(p3,
                 paste0(name, "_media_group"),
                 width,
                 height,
                 is_appendix,
                 "descriptive")
  }
  
  # Return a list of all plot objects
  return(
    list(
      frequency_comparison = p1,
      media_type_agreement = p2,
      media_group_agreement = p3
    )
  )
}

plot_trust_institutions <- function(data,
                                    labels,
                                    export = FALSE,
                                    name = "trust_institutions",
                                    width = 2400,
                                    height = 1200,
                                    is_appendix = FALSE) {
  
  # Institution names from the label table (tables/sem_indicator_labels.csv,
  # variables TrustInstitutions_*), so the figure and the indicator table use
  # the same names
  institution_mapping <- labels %>%
    filter(str_starts(variable, "TrustInstitutions_")) %>%
    transmute(code = str_remove(variable, "^TrustInstitutions_"), name = label)
  data_codes <- str_remove(grep("^TrustInstitutions_", names(data), value = TRUE),
                           "^TrustInstitutions_")
  if (!setequal(institution_mapping$code, data_codes) || anyDuplicated(institution_mapping$code)) {
    stop("plot_trust_institutions: the label table and the data do not have the same trust items",
         call. = FALSE)
  }
  
  # Create a mapping for trust levels and translate to English
  trust_levels <- c(
    "keine Angabe möglich" = "NA",  # Changed to "NA" as requested
    "1 - sehr wenig Vertrauen" = "Very low trust",
    "2 - wenig Vertrauen" = "Low trust", 
    "3 - weder wenig noch viel Vertrauen" = "Neutral",
    "4 - viel Vertrauen" = "High trust",
    "5 - sehr viel Vertrauen" = "Very high trust"
  )
  
  # Create numeric mapping for calculations
  trust_numeric <- c(
    "1 - sehr wenig Vertrauen" = 1,
    "2 - wenig Vertrauen" = 2,
    "3 - weder wenig noch viel Vertrauen" = 3,
    "4 - viel Vertrauen" = 4,
    "5 - sehr viel Vertrauen" = 5,
    "keine Angabe möglich" = NA  # Keep as NA for calculations
  )
  
  # Select all trust columns and convert to long format
  trust_long <- data %>%
    select(starts_with("TrustInstitutions_")) %>%
    pivot_longer(
      cols = everything(),
      names_to = "institution_code",
      values_to = "trust_level_de"
    ) %>%
    # Extract just the institution code from the column name
    mutate(
      institution_code = str_replace(institution_code, "TrustInstitutions_", "")
    ) %>%
    # Join with institution mapping
    left_join(institution_mapping, by = c("institution_code" = "code")) %>%
    # Add English trust level labels and numeric values
    mutate(
      trust_level = trust_levels[trust_level_de],
      trust_numeric = trust_numeric[trust_level_de],
      # Make trust level an ordered factor with specified order
      trust_level = factor(trust_level, 
                           levels = c(
                             "NA",  # "NA" first (leftmost)
                             "Very low trust", 
                             "Low trust", 
                             "Neutral", 
                             "High trust", 
                             "Very high trust"
                           ),
                           ordered = TRUE)
    )
  
  # Calculate percentages for each trust level and institution
  trust_summary <- trust_long %>%
    group_by(name, trust_level) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(name) %>%
    mutate(
      total = sum(count),
      percentage = count / total * 100
    )
  
  # Calculate mean trust score for ordering institutions (exclude NA values)
  mean_trust <- trust_long %>%
    filter(!is.na(trust_numeric)) %>%  # Filter out NA responses for mean calculation
    group_by(name) %>%
    summarise(
      mean_score = mean(trust_numeric, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Join the mean scores to the summary data
  trust_summary <- trust_summary %>%
    left_join(mean_trust, by = "name")
  
  # Create a colorblind-friendly palette using viridis
  # Adding a gray color for "NA"
  trust_colors <- c("NA" = "#CCCCCC")
  viridis_palette <- viridis::viridis(5, option = "plasma")
  trust_colors <- c(trust_colors, setNames(viridis_palette, 
                                           c("Very low trust", "Low trust", "Neutral", 
                                             "High trust", "Very high trust")))
  
  # Create the plot
  p <- ggplot(trust_summary, 
              aes(x = reorder(name, mean_score), 
                  y = percentage, 
                  fill = trust_level)) +
    geom_bar(stat = "identity", position = position_fill(reverse = TRUE), width = 0.7) +
    geom_text(
      aes(
        label = ifelse(percentage >= 8, sprintf("%.0f%%", percentage), ""),
        y = percentage/100
      ),
      position = position_fill(vjust = 0.5, reverse = TRUE),
      color = "white",
      fontface = "bold",
      size = 3
    ) +
    labs(
      title = "Trust in Health Institutions",
      subtitle = "Distribution of trust levels across different health organizations",
      x = "",
      y = "Proportion",
      fill = "Trust Level",
      caption = paste0("Data from survey sample (n=", nrow(data), ")")
    ) +
    scale_fill_manual(values = trust_colors) +
    scale_y_continuous(labels = scales::percent) +
    # Label-table names can be long: wrap at 40 characters
    scale_x_discrete(labels = function(x) stringr::str_wrap(x, 40)) +
    coord_flip() +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 16, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = 12, hjust = 0),
      axis.title.y = element_blank(),
      axis.text.y = element_text(size = 10),
      legend.position = "bottom",
      legend.title = element_text(size = 11),
      legend.text = element_text(size = 10),
      panel.grid.major.y = element_blank(),
      # Title, subtitle, caption and legend aligned to the whole figure, not the panel
      plot.title.position = "plot",
      plot.caption.position = "plot",
      legend.location = "plot"
    )
  
  # Use the existing export_plots function if requested
  if (export) {
    export_plots(p, name, width, height, is_appendix, "descriptive")
  }
  
  # Return the plot object
  return(p)
}

## Quota comparison ----

### AgexGender ----

# Function to compare AgexGender quota between census data and our data
compare_agexgender_quotas <- function(csv_file_path, data) {
  # Read the CSV file
  quota_data <- read.csv(csv_file_path, sep = ";", stringsAsFactors = FALSE)
  
  # Make sure quota data is properly formatted
  colnames(quota_data) <- c("AgexGenderQuota", "csv_quota")
  
  # Convert to data frame
  df_aggregated <- data.frame(
    AgexGenderQuota = names(table(data$AgexGenderQuota)),
    df_count = as.numeric(table(data$AgexGenderQuota)),
    stringsAsFactors = FALSE
  )
  
  # Merge with the quota data
  merged_data <- merge(
    quota_data,
    df_aggregated,
    by = "AgexGenderQuota",
    all = TRUE
  )
  
  # Replace NAs with 0 for counts that don't exist
  merged_data$df_count[is.na(merged_data$df_count)] <- 0
  merged_data$csv_quota[is.na(merged_data$csv_quota)] <- 0
  
  # Calculate differences
  merged_data$quota_difference <- merged_data$df_count - merged_data$csv_quota
  merged_data$abs_difference <- abs(merged_data$quota_difference)
  
  # Extract gender and age for better reporting
  # merged_data$gender <- substr(merged_data$AgexGenderQuota, 1, 1)
  # merged_data$age_group <- substr(merged_data$AgexGenderQuota, 2, nchar(merged_data$AgexGenderQuota))
  
  # Create a summary
  comparison_summary <- list(
    total_quota_groups = nrow(merged_data),
    exact_matches = sum(merged_data$quota_difference == 0, na.rm = TRUE),
    underrepresented = sum(merged_data$quota_difference < 0, na.rm = TRUE),
    overrepresented = sum(merged_data$quota_difference > 0, na.rm = TRUE),
    max_difference = max(merged_data$abs_difference, na.rm = TRUE),
    mean_difference = mean(merged_data$abs_difference, na.rm = TRUE),
    total_csv_quota = sum(merged_data$csv_quota, na.rm = TRUE),
    total_df_count = sum(merged_data$df_count, na.rm = TRUE),
    overall_difference = sum(merged_data$df_count, na.rm = TRUE) - sum(merged_data$csv_quota, na.rm = TRUE),
    detailed_comparison = merged_data
  )
  
  # Return the comparison results
  return(comparison_summary)
}

# Visualization function to help understand the differences
visualize_agexgender_quota_comparison <- function(comparison_result,
                                                  export = FALSE,
                                                  name = "AgexGender_Quota",
                                                  width = 2400,
                                                  height = 1200,
                                                  is_appendix = FALSE) {
  
  # Create a plot of differences
  plot_data <- comparison_result$detailed_comparison
  
  # Create the bar chart
  p1 <- ggplot(plot_data, aes(x = AgexGenderQuota, y = quota_difference)) +
    geom_bar(stat = "identity", aes(fill = quota_difference < 0)) +
    scale_fill_manual(values = c("lightblue", "salmon"), 
                      labels = c("Overrepresented", "Underrepresented"),
                      name = "Status") +
    labs(
      title = "Quota Differences by Gender and Age Group",
      subtitle = "Negative values indicate underrepresentation",
      x = "Gender-Age Group",
      y = "Difference (Actual - Expected)"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Create the comparison plot
  p2 <- ggplot(plot_data, aes(x = AgexGenderQuota)) +
    geom_bar(aes(y = csv_quota), stat = "identity", fill = "darkgreen", alpha = 0.7) +
    geom_bar(aes(y = df_count), stat = "identity", fill = "orange", alpha = 0.7) +
    labs(
      title = "Expected vs Actual Counts",
      subtitle = "Dark green indicates expected counts, orange indicates actual counts",
      x = "Gender-Age Group",
      y = "Count"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Export plots if requested
  if (export) {
    export_plots(p1, paste0(name, "_Differences"), width, height, is_appendix, "descriptive/quota")
    export_plots(p2, paste0(name, "_Comparison"), width, height, is_appendix, "descriptive/quota")
  }
  
  # Return both plots
  return(list(difference_plot = p1, comparison_plot = p2))
}

### State ----

# Function to compare State quota between census data and our data
compare_state_quotas <- function(csv_file_path, data) {
  # Read the CSV file
  quota_data <- read.csv(csv_file_path, sep = ";", stringsAsFactors = FALSE)
  
  # Make sure quota data is properly formatted
  colnames(quota_data) <- c("State", "csv_quota")
  
  # Convert to data frame
  df_aggregated <- data.frame(
    State = names(table(data$State)),
    df_count = as.numeric(table(data$State)),
    stringsAsFactors = FALSE
  )
  
  # Merge with the quota data
  merged_data <- merge(
    quota_data,
    df_aggregated,
    by = "State",
    all = TRUE
  )
  
  # Replace NAs with 0 for counts that don't exist
  merged_data$df_count[is.na(merged_data$df_count)] <- 0
  merged_data$csv_quota[is.na(merged_data$csv_quota)] <- 0
  
  # Calculate differences
  merged_data$quota_difference <- merged_data$df_count - merged_data$csv_quota
  merged_data$abs_difference <- abs(merged_data$quota_difference)
  
  # Extract gender and age for better reporting
  # merged_data$gender <- substr(merged_data$AgexGenderQuota, 1, 1)
  # merged_data$age_group <- substr(merged_data$AgexGenderQuota, 2, nchar(merged_data$AgexGenderQuota))
  
  # Create a summary
  comparison_summary <- list(
    total_quota_groups = nrow(merged_data),
    exact_matches = sum(merged_data$quota_difference == 0, na.rm = TRUE),
    underrepresented = sum(merged_data$quota_difference < 0, na.rm = TRUE),
    overrepresented = sum(merged_data$quota_difference > 0, na.rm = TRUE),
    max_difference = max(merged_data$abs_difference, na.rm = TRUE),
    mean_difference = mean(merged_data$abs_difference, na.rm = TRUE),
    total_csv_quota = sum(merged_data$csv_quota, na.rm = TRUE),
    total_df_count = sum(merged_data$df_count, na.rm = TRUE),
    overall_difference = sum(merged_data$df_count, na.rm = TRUE) - sum(merged_data$csv_quota, na.rm = TRUE),
    detailed_comparison = merged_data
  )
  
  # Return the comparison results
  return(comparison_summary)
}

# Visualization function to help understand the differences
visualize_state_quota_comparison <- function(comparison_result,
                                             export = FALSE,
                                             name = "State_Quota",
                                             width = 2400,
                                             height = 1200,
                                             is_appendix = FALSE) {
  
  # Create a plot of differences
  plot_data <- comparison_result$detailed_comparison
  
  # Create the bar chart
  p1 <- ggplot(plot_data, aes(x = State, y = quota_difference)) +
    geom_bar(stat = "identity", aes(fill = quota_difference < 0)) +
    scale_fill_manual(values = c("lightblue", "salmon"), 
                      labels = c("Overrepresented", "Underrepresented"),
                      name = "Status") +
    labs(
      title = "Quota Differences by State",
      subtitle = "Negative values indicate underrepresentation",
      x = "State",
      y = "Difference (Actual - Expected)"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Create the comparison plot
  p2 <- ggplot(plot_data, aes(x = State)) +
    geom_bar(aes(y = csv_quota), stat = "identity", fill = "darkgreen", alpha = 0.7) +
    geom_bar(aes(y = df_count), stat = "identity", fill = "orange", alpha = 0.7) +
    labs(
      title = "Expected vs Actual Counts",
      subtitle = "Dark green indicates expected counts, orange indicates actual counts",
      x = "State",
      y = "Count"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Export plots if requested
  if (export) {
    export_plots(p1, paste0(name, "_Differences"), width, height, is_appendix, "descriptive/quota")
    export_plots(p2, paste0(name, "_Comparison"), width, height, is_appendix, "descriptive/quota")
  }
  
  # Return both plots
  return(list(difference_plot = p1, comparison_plot = p2))
}


## Trust mapping ----

trust_mapping_function <- function(x) {
  case_when(
    x == "1 - sehr wenig Vertrauen" ~ 1,
    x == "2 - wenig Vertrauen" ~ 2,
    x == "3 - weder wenig noch viel Vertrauen" ~ 3,
    x == "4 - viel Vertrauen" ~ 4,
    x == "5 - sehr viel Vertrauen" ~ 5,
    x == "keine Angabe möglich" ~ NA_real_,
    TRUE ~ NA_real_  # any other unexpected values
  )
}

add_trust_scores <- function(data) {
  
  # trust score
  data <- data %>%
    mutate(across(
      starts_with("TrustInstitutions_") & !matches("TrustInstitutions_Gen"),
      ~ trust_mapping_function(.x),
      .names = "{col}_numeric"
    ))
  data <- data %>%
    rowwise() %>%
    mutate(trust_score = round(mean(c_across(starts_with("TrustInstitutions_") & ends_with("numeric")), na.rm = TRUE))) %>%
    ungroup()
  
  data <- data %>% 
    mutate(trust_gen = as.numeric(TrustInstitutions_Gen))
  
  return(data)
}

## C19 risk overall ----

# The six answer levels coded 1-6 in their order (response_levels in plot_c19()),
# as in the SEM (factor codes, prepare_sem_data()) and in
# classifier/04_train_group_classifier.R. Reports 06 and 08 also use it for the
# attitude score (add_attitude_scores()).
c19_risk_function <- function(x) {
  case_when(
    x == "stimme gar nicht zu" ~ 1,
    x == "stimme weitgehend nicht zu" ~ 2,
    x == "stimme eher nicht zu" ~ 3,
    x == "stimme eher zu" ~ 4,
    x == "stimme weitgehend zu" ~ 5,
    x == "stimme voll und ganz zu" ~ 6,
    TRUE ~ NA_real_  # any other unexpected values
  )
}

add_c19_risk <- function(data) {
  
  # c19 risk
  data <- data %>%
    mutate(c19_risk = c19_risk_function(C19Self_C19Risk))
  
  return(data)  
}

# H1/H2 ---- 
# The higher the perceived willingness of others to show health behavior, the higher one's own willingness to do so.

prepare_sem_data <- function(data) {
  sem_data <- data %>% 
    select(
      starts_with("C19Self"),
      starts_with("TrustInstitutions"),
      starts_with("CostsSelf"),
      starts_with("Measures"),
      starts_with("MediaFrequency")
    ) %>%
    mutate(
      across(starts_with("TrustInstitutions"), trust_mapping_function),  # Apply trust_mapping_function to TrustInstitutions
      across(!starts_with("TrustInstitutions"), as.numeric)              # Convert all other columns to numeric
    )
  
  return(sem_data)
}

prepare_cor_data <- function(data) {
  cor_data <- data %>% 
    select(
      Gender, AgeCurrent, State, EducationGeneral, EducationVocational, HiContactJob,
      MediaFrequency_New, MediaFrequency_Trad, LeftRight_LeftRight, RuralUrban_RuralUrban,
      starts_with("C19Self"),
      starts_with("TrustInstitutions"),
      starts_with("CostsSelf"),
      starts_with("Measures"),
      starts_with("MediaFrequency")
    ) %>%
    mutate(
      across(starts_with("TrustInstitutions"), trust_mapping_function),  # Apply trust_mapping_function to TrustInstitutions
      across(-c(Gender, AgeCurrent, State, EducationGeneral, EducationVocational, HiContactJob, 
                LeftRight_LeftRight, RuralUrban_RuralUrban, 
                starts_with("TrustInstitutions")), as.numeric) # Convert other numeric columns
    )
  
  return(cor_data)
}

# H3 ----
# The willingness to implement health behavior (wearing a mask, keeping distance, getting vaccinated) varies in terms of the strength and direction of behavioral adaptation, depending on the specific combination of social group (household, friends, work colleagues, general population) and health behavior considered.

# Creates influence response function (IRF) data for a defined measure ("Mask", "Distancing", "Vaccination") and reference group ("Household", "Friends", "Work", "Country"), including averages for each scenario (low, mid, high).
create_irf_data <- function(data, model_func = NA, control = NA) {
  
  irf_data <- list()
  
  # data preparation for 12 plots:  3 measures x 4 reference groups, 
  for (measure in c("Mask", "Distancing", "Vaccination")) {
    for (ref_group in c("Household", "Friends", "Work", "Country")) {
      
      # Individual data -- low, mid, and high point per participant:
      individual <- data.frame(
        id     = 1:nrow(data),
        low_x  = data[[paste0("Measures", ref_group, "_", measure)]] / 2,
        low_y  = data[[paste0("ChangeLess", ref_group, "_", measure)]],
        mid_x  = data[[paste0("Measures", ref_group, "_", measure)]],
        mid_y  = data[[paste0("MeasuresSelf_", measure)]],
        high_x = (100 - data[[paste0("Measures", ref_group, "_", measure)]]) / 2 + data[[paste0("Measures", ref_group, "_", measure)]],
        high_y = data[[paste0("ChangeMore", ref_group, "_", measure)]]
      ) 
      # add control variable if specified
      if (!is.na(control)) {
        individual[[control]] <- data[[control]]
      }
      # convert to long data format
      individual <- individual %>% 
        pivot_longer(
          cols          = starts_with(c("low", "mid", "high")),
          names_to      = c("scenario", ".value"),
          names_pattern = "(low|mid|high)_(x|y)"
        ) %>% 
        mutate(scenario_order = case_when(
          scenario == "low" ~ 1,
          scenario == "mid"  ~ 2,
          scenario == "high" ~ 3
        )) %>%
        arrange(id, scenario_order)
      # add factors and levels
      individual$id <- as.factor(individual$id)
      individual$scenario <- factor(individual$scenario, levels = c("low", "mid", "high"))
      # remove entries with NAs
      individual <- individual %>%
        filter(
          !is.na(y), 
          !is.na(x), 
          if (!is.na(control)) !is.na(.data[[control]]) else TRUE
        )
      
      # Summary data -- create summary statistics over all participants
      summary <- individual %>%
        group_by(scenario) %>%
        summarise(
          mean_x = mean(x, na.rm = TRUE),
          mean_y = mean(y, na.rm = TRUE),
          sd_x = sd(x, na.rm = TRUE),
          sd_y = sd(y, na.rm = TRUE),
          n = n(),
          se_x = sd_x / sqrt(n),
          se_y = sd_y / sqrt(n)
        )
      
      # Model data -- estimate linear, polynomial, and sigmoidal regression models
      aic_values <- c()
      # linear
      if (is.na(model_func) | model_func == "linear") {
        if (is.na(control)) {
          model_formula_linear <- as.formula("y ~ x + (1 | id)")
        } else {
          model_formula_linear <- as.formula(paste0("y ~ x + ", control, " + (1 | id)"))
        }
        model_linear <- lmer(model_formula_linear, data = individual, REML = FALSE)
        aic_values <- c(aic_values, linear = AIC(model_linear))
      }
      # quadratic
      if (is.na(model_func) | model_func == "quadratic") {
        if (is.na(control)) {
          model_formula_quadratic <- as.formula("y ~ x + I(x^2) + (1 | id)")
        } else {
          model_formula_quadratic <- as.formula(paste0("y ~ x + ", control, " + I(x^2) + (1 | id)"))
        }
        model_quadratic <- lmer(model_formula_quadratic, data = individual, REML = FALSE)
        aic_values <- c(aic_values, quadratic = AIC(model_quadratic))
      }
      # cubic. Here x is participant-specific (M/2, M and (100 + M)/2, M: the perceived
      # willingness of the group), so I(x^3) is identified, unlike in
      # create_normalized_irf_data(), where the cubic fit equals the quadratic one
      if (is.na(model_func) | model_func == "cubic") {
        if (is.na(control)) {
          model_formula_cubic <- as.formula("y ~ x + I(x^2) + I(x^3) + (1 | id)")
        } else {
          model_formula_cubic <- as.formula(paste0("y ~ x * ", control, " + I(x^2) * ", control, " + I(x^3) * ", control, " + (1 | id)"))
        }
        model_cubic <- lmer(model_formula_cubic, data = individual, REML = FALSE)
        aic_values <- c(aic_values, cubic = AIC(model_cubic))
      }
      # sigmoidal
      if (is.na(model_func) | model_func == "sigmoidal") {
        Asym0 <- max(individual$y, na.rm = TRUE) * 0.8   # lower slightly to reduce effects of outliers
        xmid0 <- mean(individual$x, na.rm = TRUE)
        scal0 <- sd(individual$x, na.rm = TRUE) / 2
        if (is.na(control)) {
          fixed_effects <- list(
            Asym ~ 1,
            xmid ~ 1,
            scal ~ 1)
          start_vals <- list(
            fixed = c(
              "Asym.(Intercept)" = Asym0,
              "xmid.(Intercept)" = xmid0,
              "scal.(Intercept)" = scal0))
        } else {
          fixed_effects <- list(
            as.formula(paste("Asym ~", control)),
            xmid ~ 1,
            scal ~ 1)
          
          start_vals_fixed <- c(Asym0, 0, xmid0, scal0)
          names(start_vals_fixed) <- c(
            paste0("Asym.", c("(Intercept)", control)),
            "xmid.(Intercept)",
            "scal.(Intercept)"
          )
          start_vals <- list(
            fixed = start_vals_fixed
          )
        }
        model_sigmoidal <- nlme(
          model = y ~ SSlogis(x, Asym, xmid, scal),
          data = individual,
          fixed = fixed_effects,
          random = Asym ~ 1 | id,
          start = start_vals,
          na.action = na.omit,
          control = nlmeControl(pnlsTol = 1e-6, maxIter = 1000)
        )
        aic_values <- c(aic_values, sigmoidal = AIC(model_sigmoidal))
      }
      
      # Prepare model predictions
      prediction_data <- data.frame(x = seq(min(individual$x, na.rm = TRUE), max(individual$x, na.rm = TRUE), length.out = 101))
      
      # If a control variable exists, create combinations of `x` and unique control levels
      if (!is.na(control)) {
        prediction_data <- tidyr::crossing(
          x = seq(min(individual$x, na.rm = TRUE), max(individual$x, na.rm = TRUE), length.out = 101),
          control = unique(individual[[control]])
        ) %>%
          rename_with(~ control, .cols = "control")  # Rename the `control` column to match the variable name
      }
      
      # Add quadratic and cubic terms if needed
      if (model_func %in% c("quadratic", "cubic")) {
        prediction_data <- prediction_data %>%
          mutate(
            x2 = x^2,
            x3 = ifelse(model_func == "cubic", x^3, NA)
          )
      }
      
      # select and apply the appropriate model
      if (is.na(model_func)) {
        model_func <- names(aic_values)[which.min(aic_values)]
      }
      
      if (model_func == "linear") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_linear, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "linear",
          "model" = model_linear,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "quadratic") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_quadratic, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "quadratic",
          "model" = model_quadratic,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "cubic") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_cubic, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "cubic",
          "model" = model_cubic,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "sigmoidal") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_sigmoidal, newdata = ., level = 0))
        model <- list(
          "model_name" = "sigmoidal",
          "model" = model_sigmoidal,
          "model_predictions" = prediction_data
        )
      } else {
        stop(paste0("Error: no best fitting model for ", measure, " - ", ref_group))
      }
      
      print(paste0("Model used for ", measure, " and ", ref_group, ": ", model$model_name))
      
      # IRF data per condition
      irf_data[[paste(measure, "-", ref_group)]] <- list(
        "individual" = individual,
        "summary" = summary,
        "model" = model
      )
    }
  }
  
  return(irf_data)
}

create_normalized_irf_data <- function(data, model_func = NA, control = NA) {
  
  irf_data <- list()
  
  # data preparation for 12 plots:  3 measures x 4 reference groups, 
  for (measure in c("Mask", "Distancing", "Vaccination")) {
    for (ref_group in c("Household", "Friends", "Work", "Country")) {
      
      # Individual data -- low, mid, and high point per participant:
      individual <- data.frame(
        id     = 1:nrow(data),
        low_x  = 0,
        low_y  = data[[paste0("ChangeLess", ref_group, "_", measure)]],
        mid_x  = 50,
        mid_y  = data[[paste0("MeasuresSelf_", measure)]],
        high_x = 100,
        high_y = data[[paste0("ChangeMore", ref_group, "_", measure)]]
      ) 
      # add control variable if specified
      if (!is.na(control)) {
        individual[[control]] <- data[[control]]
      }
      # convert to long data format
      individual <- individual %>% 
        pivot_longer(
          cols          = starts_with(c("low", "mid", "high")),
          names_to      = c("scenario", ".value"),
          names_pattern = "(low|mid|high)_(x|y)"
        ) %>% 
        mutate(scenario_order = case_when(
          scenario == "low" ~ 1,
          scenario == "mid"  ~ 2,
          scenario == "high" ~ 3
        )) %>%
        arrange(id, scenario_order)
      # add factors and levels
      individual$id <- as.factor(individual$id)
      individual$scenario <- factor(individual$scenario, levels = c("low", "mid", "high"))
      # remove entries with NAs
      individual <- individual %>%
        filter(
          !is.na(y), 
          !is.na(x), 
          if (!is.na(control)) !is.na(.data[[control]]) else TRUE
        )
      
      # Summary data -- create summary statistics over all participants
      summary <- individual %>%
        group_by(scenario) %>%
        summarise(
          mean_x = mean(x, na.rm = TRUE),
          mean_y = mean(y, na.rm = TRUE),
          sd_x = sd(x, na.rm = TRUE),
          sd_y = sd(y, na.rm = TRUE),
          n = n(),
          se_x = sd_x / sqrt(n),
          se_y = sd_y / sqrt(n)
        )
      
      # Model data -- estimate linear, polynomial, and sigmoidal regression models
      aic_values <- c()
      # linear
      if (is.na(model_func) | model_func == "linear") {
        if (is.na(control)) {
          model_formula_linear <- as.formula("y ~ x + (1 | id)")
        } else {
          model_formula_linear <- as.formula(paste0("y ~ x + ", control, " + (1 | id)"))
        }
        model_linear <- lmer(model_formula_linear, data = individual, REML = FALSE)
        aic_values <- c(aic_values, linear = AIC(model_linear))
      }
      # quadratic
      if (is.na(model_func) | model_func == "quadratic") {
        if (is.na(control)) {
          model_formula_quadratic <- as.formula("y ~ x + I(x^2) + (1 | id)")
        } else {
          model_formula_quadratic <- as.formula(paste0("y ~ x + ", control, " + I(x^2) + (1 | id)"))
        }
        model_quadratic <- lmer(model_formula_quadratic, data = individual, REML = FALSE)
        aic_values <- c(aic_values, quadratic = AIC(model_quadratic))
      }
      # cubic. With the three measured points x = 0, 50 and 100, I(x^3) is a linear
      # combination of 1, x and x^2 (x^3 = 150 x^2 - 5000 x there), so lmer() drops it:
      # the cubic AIC equals the quadratic AIC, and which.min() keeps the quadratic
      if (is.na(model_func) | model_func == "cubic") {
        if (is.na(control)) {
          model_formula_cubic <- as.formula("y ~ x + I(x^2) + I(x^3) + (1 | id)")
        } else {
          model_formula_cubic <- as.formula(paste0("y ~ x * ", control, " + I(x^2) * ", control, " + I(x^3) * ", control, " + (1 | id)"))
        }
        model_cubic <- lmer(model_formula_cubic, data = individual, REML = FALSE)
        aic_values <- c(aic_values, cubic = AIC(model_cubic))
      }
      # sigmoidal
      if (is.na(model_func) | model_func == "sigmoidal") {

        Asym0 <- 95
        xmid0 <- 50
        scal0 <- 15

        if (is.na(control)) {
          fixed_effects <- list(
            Asym ~ 1,
            xmid ~ 1,
            scal ~ 1)
          start_vals <- list(
            fixed = c(
              "Asym.(Intercept)" = Asym0,
              "xmid.(Intercept)" = xmid0,
              "scal.(Intercept)" = scal0))
        } else {
          fixed_effects <- list(
            as.formula(paste("Asym ~", control)),
            xmid ~ 1,
            scal ~ 1)

          start_vals_fixed <- c(Asym0, 0, xmid0, scal0)
          names(start_vals_fixed) <- c(
            paste0("Asym.", c("(Intercept)", control)),
            "xmid.(Intercept)",
            "scal.(Intercept)"
          )
          start_vals <- list(fixed = start_vals_fixed)
        }

        model_sigmoidal <- tryCatch(
          nlme(
            model = y ~ SSlogis(x, Asym, xmid, scal),
            data = individual,
            fixed = fixed_effects,
            random = Asym ~ 1 | id,
            start = start_vals,
            na.action = na.omit,
            control = nlmeControl(pnlsTol = 1e-6, maxIter = 1000)
          ),
          error = function(e) {
            warning(paste0("Sigmoidal nlme fit failed for ", measure, " - ", ref_group, ": ", conditionMessage(e)))
            NULL
          }
        )
        if (!is.null(model_sigmoidal)) {
          aic_values <- c(aic_values, sigmoidal = AIC(model_sigmoidal))
        }
      }
      
      # Prepare model predictions
      prediction_data <- data.frame(x = seq(min(individual$x, na.rm = TRUE), max(individual$x, na.rm = TRUE), length.out = 101))
      
      # If a control variable exists, create combinations of `x` and unique control levels
      if (!is.na(control)) {
        prediction_data <- tidyr::crossing(
          x = seq(min(individual$x, na.rm = TRUE), max(individual$x, na.rm = TRUE), length.out = 101),
          control = unique(individual[[control]])
        ) %>%
          rename_with(~ control, .cols = "control")  # Rename the `control` column to match the variable name
      }
      
      # Add quadratic and cubic terms if needed
      if (model_func %in% c("quadratic", "cubic")) {
        prediction_data <- prediction_data %>%
          mutate(
            x2 = x^2,
            x3 = ifelse(model_func == "cubic", x^3, NA)
          )
      }
      
      # select and apply the appropriate model
      if (is.na(model_func)) {
        model_func <- names(aic_values)[which.min(aic_values)]
      }
      
      if (model_func == "linear") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_linear, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "linear",
          "model" = model_linear,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "quadratic") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_quadratic, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "quadratic",
          "model" = model_quadratic,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "cubic") {
        prediction_data <- prediction_data %>%
          mutate(y_pred = predict(model_cubic, newdata = ., re.form = NA))
        model <- list(
          "model_name" = "cubic",
          "model" = model_cubic,
          "model_predictions" = prediction_data
        )
      } else if (model_func == "sigmoidal") {
        # Keine Skalierung nötig - beide Variablen sind bereits 0-100
        
        # Unterscheide zwischen verschiedenen Modelltypen
        if (inherits(model_sigmoidal, "nlme")) {
          prediction_data <- prediction_data %>%
            mutate(y_pred = predict(model_sigmoidal, newdata = ., level = 0))
        } else if (inherits(model_sigmoidal, "nls")) {
          prediction_data <- prediction_data %>%
            mutate(y_pred = predict(model_sigmoidal, newdata = .))
        } else if (inherits(model_sigmoidal, "lmerMod")) {
          # Lineares Fallback-Modell
          prediction_data <- prediction_data %>%
            mutate(y_pred = predict(model_sigmoidal, newdata = ., re.form = NA))
        }
        
        model <- list(
          "model_name" = "sigmoidal",
          "model" = model_sigmoidal,  # FEHLER BEHOBEN
          "model_predictions" = prediction_data
        )
      } else {
        stop(paste0("Error: no best fitting model for ", measure, " - ", ref_group))
      }
      
      print(paste0("Model used for ", measure, " and ", ref_group, ": ", model$model_name))
      
      # IRF data per condition
      irf_data[[paste(measure, "-", ref_group)]] <- list(
        "individual" = individual,
        "summary" = summary,
        "model" = model
      )
    }
  }
  
  return(irf_data)
}

improve_irf_models <- function(data) {
  
  # is female
  female_mapping_function <- function(x) {
    case_when(
      x == "weiblich" ~ 1,
      x == "männlich" ~ 0,
      x == "Ich möchte nicht antworten" ~ 0,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(is_female = female_mapping_function(Gender))
  
  # has high contact job
  high_contact_job_mapping_function <- function(x) {
    case_when(
      x == "Ja" ~ 1,
      x == "Nein" ~ 0,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(has_high_contact_job = high_contact_job_mapping_function(HiContactJob))
  
  # is East Germany
  east_germany_mapping_function <- function(x) {
    case_when(
      x == "Baden-Württemberg" ~ 0,
      x == "Bayern" ~ 0,
      x == "Berlin" ~ 0,
      x == "Brandenburg" ~ 1,
      x == "Bremen" ~ 0,
      x == "Hamburg" ~ 0,
      x == "Hessen" ~ 0,
      x == "Mecklenburg-Vorpommern" ~ 1,
      x == "Niedersachsen" ~ 0,
      x == "Nordrhein-Westfalen" ~ 0,
      x == "Rheinland-Pfalz" ~ 0,
      x == "Saarland" ~ 0,
      x == "Sachsen" ~ 1,
      x == "Sachsen-Anhalt" ~ 1,
      x == "Schleswig-Holstein" ~ 0,
      x == "Thüringen" ~ 1,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(is_east_germany = east_germany_mapping_function(State))
  
  # is rural
  data <- data %>%
    mutate(is_rural = as.numeric(as.numeric(RuralUrban_RuralUrban) <= 5))
  
  # media usage
  media_frequency_function <- function(x) {
    case_when(
      x == "mehrmals pro Monat oder seltener" ~ 1,
      x == "einmal pro Woche" ~ 2,
      x == "mehrmals pro Woche" ~ 3,
      x == "täglich" ~ 4,
      x == "mehrmals täglich" ~ 5,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(media_usage_new = media_frequency_function(MediaFrequency_New),
           media_usage_trad = media_frequency_function(MediaFrequency_Trad))
  
  aics_no_control <- c()
  aics_with_control <- c()
  control_names <- c()
  
  for (measure in c("Mask", "Distancing", "Vaccination")) {
    for (ref_group in c("Household", "Friends", "Work", "Country")) {
      
      print("##################################################")
      print(paste0("Condition: ", measure, "-", ref_group))
      print("------------------------------------------")
      
      # control variables -- used to find best model fit
      
      for (control in c("AgeCurrent", 
                        "is_female", 
                        "trust_score",
                        "trust_gen",
                        "is_east_germany", 
                        "has_high_contact_job",
                        "is_rural",
                        "media_usage_new",
                        "media_usage_trad",
                        "c19_risk",
                        "CostsSelf_Mask",
                        "CostsSelf_Distancing",
                        "CostsSelf_Vaccination"
      )
      ) {
        
        control_names <- c(control_names, control)
        
        # Individual data -- low, mid, and high point per participant:
        individual <- data.frame(
          id      = 1:nrow(data),
          control = data[[control]],
          low_x   = data[[paste0("Measures", ref_group, "_", measure)]] / 2,
          low_y   = data[[paste0("ChangeLess", ref_group, "_", measure)]],
          mid_x   = data[[paste0("Measures", ref_group, "_", measure)]],
          mid_y   = data[[paste0("MeasuresSelf_", measure)]],
          high_x  = (100 - data[[paste0("Measures", ref_group, "_", measure)]]) / 2 + data[[paste0("Measures", ref_group, "_", measure)]],
          high_y  = data[[paste0("ChangeMore", ref_group, "_", measure)]]
        ) %>%
          pivot_longer(
            cols          = starts_with(c("low", "mid", "high")),
            names_to      = c("scenario", ".value"),
            names_pattern = "(low|mid|high)_(x|y)"
          ) %>% 
          mutate(scenario_order = case_when(
            scenario == "low" ~ 1,
            scenario == "mid"  ~ 2,
            scenario == "high" ~ 3
          )) %>%
          arrange(id, scenario_order)
        
        individual$id <- as.factor(individual$id)
        individual$scenario <- factor(individual$scenario, levels = c("low", "mid", "high"))
        # Same rows for both fits: lmer() would drop rows with a missing control only from the model with it
        individual <- individual %>% filter(!is.na(control))
        
        # regression model
        model_cubic <- lmer(y ~ 
                              x + 
                              I(x^2) + 
                              I(x^3) + 
                              (1 | id), 
                            data = individual, 
                            REML = FALSE)
        model_cubic_control <- lmer(y ~ 
                                      x + 
                                      I(x^2) + 
                                      I(x^3) + 
                                      control +
                                      (1 | id), 
                                    data = individual, 
                                    REML = FALSE)
        
        aic_no_control <- AIC(model_cubic)
        aics_no_control <- c(aics_no_control, aic_no_control)
        
        aic_with_control <- AIC(model_cubic_control)
        aics_with_control <- c(aics_with_control, aic_with_control)
        
        aic_improvement <- ((aic_no_control - aic_with_control) / abs(aic_no_control)) * 100
        
        fixed_width_label <- 60
        print(sprintf("%-*s %6.4f%%", fixed_width_label, paste0("AIC improvement for ", control, ":"), aic_improvement))
        
      }
      print("------------------------------------------")
    }
  }
  
  aic_results_df <- data.frame(
    control = control_names,
    aic_no_control = aics_no_control,
    aic_with_control = aics_with_control
  )
  
  average_aic_improvement <- aic_results_df %>%
    mutate(aic_improvement = ((aic_no_control - aic_with_control) / abs(aic_no_control)) * 100) %>%
    group_by(control) %>%
    summarise(avg_improvement = mean(aic_improvement, na.rm = TRUE))
  
  print(average_aic_improvement)
  
}

# normalized version
# Returns a list: `means`, the mean relative AIC improvement per control across
# the 12 conditions (as before), and `per_condition`, one row per condition and
# control (participants, AIC without and with the control, relative improvement
# in %; both models are fitted on the same participants). The
# per-condition table is the source of tables/supp_irf_controls.*.
improve_normalized_irf_models <- function(data) {
  
  # is female
  female_mapping_function <- function(x) {
    case_when(
      x == "weiblich" ~ 1,
      x == "männlich" ~ 0,
      x == "Ich möchte nicht antworten" ~ 0,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(is_female = female_mapping_function(Gender))
  
  # has high contact job
  high_contact_job_mapping_function <- function(x) {
    case_when(
      x == "Ja" ~ 1,
      x == "Nein" ~ 0,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(has_high_contact_job = high_contact_job_mapping_function(HiContactJob))
  
  # is East Germany
  east_germany_mapping_function <- function(x) {
    case_when(
      x == "Baden-Württemberg" ~ 0,
      x == "Bayern" ~ 0,
      x == "Berlin" ~ 0,
      x == "Brandenburg" ~ 1,
      x == "Bremen" ~ 0,
      x == "Hamburg" ~ 0,
      x == "Hessen" ~ 0,
      x == "Mecklenburg-Vorpommern" ~ 1,
      x == "Niedersachsen" ~ 0,
      x == "Nordrhein-Westfalen" ~ 0,
      x == "Rheinland-Pfalz" ~ 0,
      x == "Saarland" ~ 0,
      x == "Sachsen" ~ 1,
      x == "Sachsen-Anhalt" ~ 1,
      x == "Schleswig-Holstein" ~ 0,
      x == "Thüringen" ~ 1,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(is_east_germany = east_germany_mapping_function(State))
  
  # is rural
  data <- data %>%
    mutate(is_rural = as.numeric(as.numeric(RuralUrban_RuralUrban) <= 5))
  
  # media usage
  media_frequency_function <- function(x) {
    case_when(
      x == "mehrmals pro Monat oder seltener" ~ 1,
      x == "einmal pro Woche" ~ 2,
      x == "mehrmals pro Woche" ~ 3,
      x == "täglich" ~ 4,
      x == "mehrmals täglich" ~ 5,
      TRUE ~ NA_real_  # any other unexpected values
    )
  }
  data <- data %>%
    mutate(media_usage_new = media_frequency_function(MediaFrequency_New),
           media_usage_trad = media_frequency_function(MediaFrequency_Trad))
  
  aics_no_control <- c()
  aics_with_control <- c()
  control_names <- c()
  condition_measures <- c()
  condition_ref_groups <- c()
  n_participants <- c()
  
  for (measure in c("Mask", "Distancing", "Vaccination")) {
    for (ref_group in c("Household", "Friends", "Work", "Country")) {
      
      # control variables -- used to find best model fit
      
      for (control in c("AgeCurrent", 
                        "is_female", 
                        "trust_score",
                        "trust_gen",
                        "is_east_germany", 
                        "has_high_contact_job",
                        "is_rural",
                        "media_usage_new",
                        "media_usage_trad",
                        "c19_risk",
                        "CostsSelf_Mask",
                        "CostsSelf_Distancing",
                        "CostsSelf_Vaccination"
      )
      ) {
        
        control_names <- c(control_names, control)
        condition_measures <- c(condition_measures, measure)
        condition_ref_groups <- c(condition_ref_groups, ref_group)
        
        # Individual data -- low, mid, and high point per participant:
        individual <- data.frame(
          id      = 1:nrow(data),
          control = data[[control]],
          low_x   = 0,
          low_y   = data[[paste0("ChangeLess", ref_group, "_", measure)]],
          mid_x   = 50,
          mid_y   = data[[paste0("MeasuresSelf_", measure)]],
          high_x  = 100,
          high_y  = data[[paste0("ChangeMore", ref_group, "_", measure)]]
        ) %>%
          pivot_longer(
            cols          = starts_with(c("low", "mid", "high")),
            names_to      = c("scenario", ".value"),
            names_pattern = "(low|mid|high)_(x|y)"
          ) %>% 
          mutate(scenario_order = case_when(
            scenario == "low" ~ 1,
            scenario == "mid"  ~ 2,
            scenario == "high" ~ 3
          )) %>%
          arrange(id, scenario_order)
        
        individual$id <- as.factor(individual$id)
        individual$scenario <- factor(individual$scenario, levels = c("low", "mid", "high"))
        # Same rows for both fits: lmer() would drop rows with a missing control only from the model with it
        individual <- individual %>% filter(!is.na(control))
        
        # regression model
        model_cubic <- lmer(y ~ 
                              x + 
                              I(x^2) + 
                              I(x^3) + 
                              (1 | id), 
                            data = individual, 
                            REML = FALSE)
        model_cubic_control <- lmer(y ~ 
                                      x + 
                                      I(x^2) + 
                                      I(x^3) + 
                                      control +
                                      (1 | id), 
                                    data = individual, 
                                    REML = FALSE)
        
        aic_no_control <- AIC(model_cubic)
        aics_no_control <- c(aics_no_control, aic_no_control)
        
        aic_with_control <- AIC(model_cubic_control)
        aics_with_control <- c(aics_with_control, aic_with_control)
        
        # Participants in both fits (the same rows, so the same participants)
        stopifnot(nobs(model_cubic) == nobs(model_cubic_control))
        n_participants <- c(n_participants, lme4::ngrps(model_cubic)[["id"]])
        
      }
    }
  }
  
  # One row per condition (measure-reference group, as in the old printout) and control
  aic_results_df <- data.frame(
    condition = paste0(condition_measures, "-", condition_ref_groups),
    measure = condition_measures,
    reference_group = condition_ref_groups,
    control = control_names,
    n_participants = n_participants,
    aic_no_control = aics_no_control,
    aic_with_control = aics_with_control
  ) %>%
    mutate(aic_improvement = ((aic_no_control - aic_with_control) / abs(aic_no_control)) * 100)
  
  average_aic_improvement <- aic_results_df %>%
    group_by(control) %>%
    summarise(avg_improvement = mean(aic_improvement, na.rm = TRUE))
  
  list(means = average_aic_improvement,
       per_condition = tibble::as_tibble(aic_results_df))
}

# Creates plots to visualize the influence response function (IRFs) used for H3  -- for details, see https://osf.io/h96nb
create_irf_plots <- function(irf_data, control = NULL, export = FALSE) {
  
  for (cond in names(irf_data)) {
    
    individual_data <- irf_data[[cond]]$individual
    summary_data <- irf_data[[cond]]$summary
    prediction_data <- irf_data[[cond]]$model$model_predictions
    
    irf_plot <- ggplot() +
      # color scale for scenario (points, error bars)
      scale_color_viridis_d(
        option = "B",
        direction = -1,
        begin = 0.2,
        end = 0.75,
        name = "Scenario"
      ) +
      # points
      geom_point(
        data = individual_data,
        aes(x = x, y = y, color = scenario),
        alpha = 0.05
      ) +
      # summary points
      geom_point(
        data = summary_data,
        aes(x = mean_x, y = mean_y, color = scenario),
        size = 3
      ) +
      # horizontal error bars
      geom_errorbar(
        data = summary_data,
        aes(
          y = mean_y,
          xmin = mean_x - sd_x,
          xmax = mean_x + sd_x,
          color = scenario
        ),
        orientation = "y",
        width = 0.1
      ) +
      # vertical error bars
      geom_errorbar(
        data = summary_data,
        aes(
          x = mean_x,
          ymin = mean_y - sd_y,
          ymax = mean_y + sd_y,
          color = scenario
        ),
        width = 0.1
      ) +
      guides(
        color = guide_legend(
          override.aes = list(
            linetype = NA
          )
        )
      )
    if (is.null(control)) {
      irf_plot <- irf_plot +
        # new color scale for control variable (prediction lines)
        ggnewscale::new_scale_color() +
        scale_color_manual(
          values = c("Overall" = "grey20"),
          name = "Predictions"
        ) +
        # prediction line
        geom_line(
          data = prediction_data,
          aes(x = x, y = y_pred, color = "Overall"),
          linewidth = 0.75,
          alpha = 1.0,
          show.legend = TRUE
        )
    } else {
      irf_plot <- irf_plot +
        # new color scale for control variable (prediction lines)
        ggnewscale::new_scale_color() +
        scale_color_viridis_d(
          option = "G",
          direction = -1,
          begin = 0.1,
          end = 0.9,
          name = paste0("Predictions by\n", control["name"])
        ) +
        # Prediction lines: Control legend with its own scale
        geom_line(
          data = prediction_data,
          aes(x = x, y = y_pred, color = as.factor(!!sym(control["var"]))),
          linewidth = 0.75,
          alpha = 1.0,
          show.legend = TRUE
        )
    }
    irf_plot <- irf_plot +
      # labels
      labs(
        title = paste(cond, if (!is.null(control)) paste0("(marginal effects of ", control["name"], ")") else ""),
        x = "Intention of others",
        y = "Intention of self"
      ) +
      # minimal theme
      theme_minimal()
    
    # export
    plot_name <- paste0(tolower(gsub("\\s+", "", gsub("-", "_", cond))), 
                        ifelse(!is.null(control), 
                               paste0("-", control["var"]), 
                               ""))
    if(export){
      export_plots(irf_plot, plot_name, 2400, 1200, FALSE, "irf")
    }
  }
}

# Creates plots to visualize the influence response function (IRFs) used for H3  -- for details, see https://osf.io/h96nb
create_normalized_irf_plots <- function(irf_data, control = NULL, export = FALSE) {
  
  for (cond in names(irf_data)) {
    
    individual_data <- irf_data[[cond]]$individual
    summary_data <- irf_data[[cond]]$summary
    prediction_data <- irf_data[[cond]]$model$model_predictions
    
    irf_plot <- ggplot() +
      # color scale for scenario (points, error bars)
      scale_color_viridis_d(
        option = "B",
        direction = -1,
        begin = 0.2,
        end = 0.75,
        name = "Scenario"
      ) +
      # points
      geom_point(
        data = individual_data,
        aes(x = x, y = y, color = scenario),
        alpha = 0.05
      ) +
      # summary points
      geom_point(
        data = summary_data,
        aes(x = mean_x, y = mean_y, color = scenario),
        size = 3
      ) +
      # horizontal error bars
      geom_errorbar(
        data = summary_data,
        aes(
          y = mean_y,
          xmin = mean_x - sd_x,
          xmax = mean_x + sd_x,
          color = scenario
        ),
        orientation = "y",
        width = 0.1
      ) +
      # vertical error bars
      geom_errorbar(
        data = summary_data,
        aes(
          x = mean_x,
          ymin = mean_y - sd_y,
          ymax = mean_y + sd_y,
          color = scenario
        ),
        width = 0.1
      ) +
      guides(
        color = guide_legend(
          override.aes = list(
            linetype = NA
          )
        )
      )
    if (is.null(control)) {
      irf_plot <- irf_plot +
        # new color scale for control variable (prediction lines)
        ggnewscale::new_scale_color() +
        scale_color_manual(
          values = c("Overall" = "grey20"),
          name = "Predictions"
        ) +
        # prediction line
        geom_line(
          data = prediction_data,
          aes(x = x, y = y_pred, color = "Overall"),
          linewidth = 0.75,
          alpha = 1.0,
          show.legend = TRUE
        )
    } else {
      irf_plot <- irf_plot +
        # new color scale for control variable (prediction lines)
        ggnewscale::new_scale_color() +
        scale_color_viridis_d(
          option = "G",
          direction = -1,
          begin = 0.1,
          end = 0.9,
          name = paste0("Predictions by\n", control["name"])
        ) +
        # Prediction lines: Control legend with its own scale
        geom_line(
          data = prediction_data,
          aes(x = x, y = y_pred, color = as.factor(!!sym(control["var"]))),
          linewidth = 0.75,
          alpha = 1.0,
          show.legend = TRUE
        )
    }
    irf_plot <- irf_plot +
      # labels
      labs(
        title = paste(cond, if (!is.null(control)) paste0("(marginal effects of ", control["name"], ")") else ""),
        x = "Intention of others",
        y = "Intention of self"
      ) +
      # minimal theme
      theme_minimal()
    
    # export
    plot_name <- paste0(tolower(gsub("\\s+", "", gsub("-", "_", cond))), 
                        ifelse(!is.null(control), 
                               paste0("-", control["var"]), 
                               ""))
    if(export){
      export_plots(irf_plot, plot_name, 2400, 1200, FALSE, "irf_normalized")
    }
  }
}