export_classified_data <- function(data, output_file, output_per_sensitivity = FALSE) {
  
  # Add row_id as temporary ID column to use for joins
  data <- data %>% mutate(row_id = row_number())
  
  # Create subset for final output
  final_output_columns <- data %>% select(
    row_id,
    Gender,
    AgeCurrent,
    State,
    EducationGeneral,
    EducationVocational,
    Job,
    HiContactJob,
    LeftRight_LeftRight,
    RuralUrban_RuralUrban,
    starts_with("Media"),
    starts_with("Trust"),
    starts_with("C19")
  )
  
  # Define class and group mappings
  new_order <- c(5, 4, 2, 1, 9, 7, 3, 6, 8)
  new_class_names <- c("up-up", "up-flat", "flat-up", "flat-flat", 
                       "down-down", "down-flat", "flat-down", "up-down", "down-up")
  
  # Group mapping
  group_map <- c("1" = "no-inf", 
                 "2" = "pos-inf", 
                 "3" = "neg-inf", 
                 "4" = "pos-inf", 
                 "5" = "pos-inf", 
                 "6" = "pos-neg", 
                 "7" = "neg-inf", 
                 "8" = "neg-pos", 
                 "9" = "neg-inf")
  
  # Get column names for measures and reference groups
  col_names <- names(data)
  
  # Find all Measures columns
  measures_cols <- col_names[startsWith(col_names, "Measures") & 
                               !startsWith(col_names, "MeasuresSelf")]
  
  # Extract unique reference groups and measures
  ref_groups <- list()
  measures <- list()
  
  for (col in measures_cols) {
    parts <- strsplit(col, "_")[[1]]
    if (length(parts) >= 2) {
      ref_group <- substring(parts[1], 9) # Remove "Measures" prefix
      measure <- parts[2]
      ref_groups[[ref_group]] <- ref_group
      measures[[measure]] <- measure
    }
  }
  
  ref_groups <- unique(unlist(ref_groups))
  measures <- unique(unlist(measures))
  
  # Define sensitivity range
  sensitivity_values <- 0:10
  
  # Process all sensitivities at once for each ref_group/measure
  for (ref_group in ref_groups) {
    for (measure in measures) {
      # Check if all required columns exist
      measure_col <- paste0("Measures", ref_group, "_", measure)
      less_col <- paste0("ChangeLess", ref_group, "_", measure)
      self_col <- paste0("MeasuresSelf_", measure)
      more_col <- paste0("ChangeMore", ref_group, "_", measure)
      
      if (!all(c(measure_col, less_col, self_col, more_col) %in% col_names)) {
        next
      }
      
      # Create data frame for this ref_group/measure combination
      combined_data <- data.frame(
        row_id = data$row_id
      )
      
      # Add individual data points
      combined_data[[paste0("low_x_", ref_group, "_", measure)]] <- data[[measure_col]] / 2
      combined_data[[paste0("low_y_", ref_group, "_", measure)]] <- data[[less_col]]
      combined_data[[paste0("mid_x_", ref_group, "_", measure)]] <- data[[measure_col]]
      combined_data[[paste0("mid_y_", ref_group, "_", measure)]] <- data[[self_col]]
      combined_data[[paste0("high_x_", ref_group, "_", measure)]] <- (100 - data[[measure_col]]) / 2 + data[[measure_col]]
      combined_data[[paste0("high_y_", ref_group, "_", measure)]] <- data[[more_col]]
      
      # Add difference calculations
      diff_LM <- data[[self_col]] - data[[less_col]]
      diff_MH <- data[[more_col]] - data[[self_col]]
      
      combined_data[[paste0("diff_LM_", ref_group, "_", measure)]] <- diff_LM
      combined_data[[paste0("diff_MH_", ref_group, "_", measure)]] <- diff_MH
      
      # For each sensitivity value
      for (sensitivity in sensitivity_values) {
        # Calculate numeric class for this sensitivity
        numeric_class <- case_when(
          abs(diff_LM) <= sensitivity & abs(diff_MH) <= sensitivity ~ 1,
          abs(diff_LM) <= sensitivity & diff_MH > sensitivity ~ 2,
          abs(diff_LM) <= sensitivity & diff_MH < -sensitivity ~ 3,
          diff_LM > sensitivity & abs(diff_MH) <= sensitivity ~ 4,
          diff_LM > sensitivity & diff_MH > sensitivity ~ 5,
          diff_LM > sensitivity & diff_MH < -sensitivity ~ 6,
          diff_LM < -sensitivity & abs(diff_MH) <= sensitivity ~ 7,
          diff_LM < -sensitivity & diff_MH > sensitivity ~ 8,
          diff_LM < -sensitivity & diff_MH < -sensitivity ~ 9,
          TRUE ~ NA_real_
        )
        
        # Add numeric class, named class and group to combined_data
        combined_data[[paste0("numeric_class_", ref_group, "_", measure, "_s", sensitivity)]] <- numeric_class
        combined_data[[paste0("class_", ref_group, "_", measure, "_s", sensitivity)]] <- 
          new_class_names[match(numeric_class, new_order)]
        combined_data[[paste0("group_", ref_group, "_", measure, "_s", sensitivity)]] <- 
          group_map[as.character(numeric_class)]
      }
      
      # Add combined data to final output
      final_output_columns <- final_output_columns %>% 
        left_join(combined_data, by = "row_id")
    }
  }
  
  # If requested, create separate files for each sensitivity
  if (output_per_sensitivity) {
    for (sensitivity in sensitivity_values) {
      # Get column names for this sensitivity
      sens_cols <- grep(paste0("_s", sensitivity, "$"), names(final_output_columns), value = TRUE)
      
      if (length(sens_cols) > 0) {
        # Create subset containing base columns and this sensitivity's columns
        sens_output <- final_output_columns %>% 
          select(-row_id, -matches("_s[0-9]+$")) %>%  # Remove row_id and other sensitivity columns
          bind_cols(final_output_columns %>% select(all_of(sens_cols)))
        
        # Create sensitivity-specific output file
        sens_output_file <- sub("\\.csv$", paste0("_s", sensitivity, ".csv"), output_file)
        write_csv(sens_output, sens_output_file)
      }
    }
  }
  
  # Remove row_id from the final output before writing to CSV
  final_output_columns <- final_output_columns %>% select(-row_id)
  
  # Write the complete output to CSV
  write_csv(final_output_columns, output_file)
  
  # Return the final data
  return(final_output_columns)
}