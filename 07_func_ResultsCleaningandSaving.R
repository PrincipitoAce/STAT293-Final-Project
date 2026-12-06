# Input: Numeric vector x
# Output: Mean of non-missing values (scalar), or NA
# FUNCTION for calculating the mean while excluding missing values
mean_na <- function(x) {
  # Return NA if all values are missing
  if (all(is.na(x))) {
    return(NA_real_)
  }
  # Calc mean excluding missing values
  return(mean(x, na.rm = TRUE))
}

# Input: Numeric vector x
# Output: Standard deviation (scalar), or NA
# FUNCTION for calculating SD while excluding missing values
sd_na <- function(x) {
  
  # Count finite observations
  num_finite <- sum(is.finite(x))
  # Return NA if fewer than two finite observations exist
  if (num_finite < 2) {
    return(NA_real_)
  }
  # Calc SD excluding missing values
  return(sd(x, na.rm = TRUE))
}

# Input: results = table of accumulated simulation results
# Output: Summary table (returned invisibly)
#         Five CSV files saved to output_dir (output_dir from setup) 
# FUNCTION for summarizing and saving sim results after each model fit
write_snapshots <- function(results) {
  
  # Stop if no simulation results are available
  if (nrow(results) == 0) {
    return(invisible(NULL))
  }
  
  #### Creating summary table
  # Group results by simulation condition (id) and fitted model
  # calc summary statistics across replications
  summary <- results %>%
    group_by(id, model) %>%
    summarise(
      
      # Number of attempted and successful model fits
      attempted = n(),
      successful = sum(status == "OK"),
      # Overall forecast accuracy
      mean_MSFE = mean_na(MSFE),
      sd_MSFE = sd_na(MSFE),
      # Oracle comparison and BigVAR forecast loss
      relative_oracle = mean_na(relative_oracle),
      BigVAR_loss = mean_na(package_loss),
      # Monte Carlo standard error of mean MSFE
      MCSE = sd_MSFE / sqrt(successful),
      # MSFE for responses with and without direct exo effects
      direct_MSFE = mean_na(MSFE_direct),
      other_MSFE = mean_na(MSFE_other),
      # Endo coeff estimation accuracy
      Phi_absolute = mean_na(Phi_absolute),
      Phi_absolute_SD = sd_na(Phi_absolute),
      Phi_error = mean_na(Phi_error),
      # Endo coeff selection accuracy
      Phi_TPR = mean_na(Phi_TPR),
      Phi_FPR = mean_na(Phi_FPR),
      # Exo coeff estimation accuracy
      beta_absolute = mean_na(beta_absolute),
      beta_absolute_SD = sd_na(beta_absolute),
      # Exo coeff selection accuracy
      beta_TPR = mean_na(beta_TPR),
      beta_FPR = mean_na(beta_FPR),
      
      # Remove grouping after calculating summaries
      .groups = "drop"
    )
  
  
  #### Creating simulation progress table
  # Count model fits by condition, model, and fitting status
  progress <- results %>%
    count(id, model, status, name = "fits")
  
  
  #### Creating runtime summary table
  # Calc num of fits and average runtime (seconds)
  # for each simulation condition and model
  runtime <- results %>%
    group_by(id, model) %>%
    summarise(
      fits = n(),
      mean_seconds = mean(seconds),
      .groups = "drop")
  
  
  #### Creating model error table
  
  # Extract unsuccessful model fits
  errors <- filter(results, status != "OK")
  
  #### Organizing tables to save
  # Create named list of all five tables
  tables <- list(
    Current_Results = results,
    Current_Summary = summary,
    Simulation_Progress = progress,
    Runtime_Summary = runtime,
    Model_Errors = errors
  )
  
  
  #### Saving updated CSV files
  # Loop through each table
  for (nm in names(tables)) {
    
    # Extract table to save
    current_table <- tables[[nm]]
    # Create CSV file name
    file_name <- paste0(nm, ".csv")
    # Specify location for saving CSV file
    file_path <- file.path(output_dir, file_name)
    
    # Save table without row names
    # If saving fails, display error WITHOUT stopping simulation
    tryCatch(
      write.csv(current_table, file_path, row.names = FALSE),
      error = function(e) {
        message("Snapshot write failed: ", conditionMessage(e))
      }
    )
  }
  
  # Return summary table without automatically printing it
  return(invisible(summary))
}