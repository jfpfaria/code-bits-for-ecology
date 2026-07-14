# NicheMapR Variable Preparation
# Script by Joaquim Filipe Faria (jfpfaria@gmail.com)
# Last updated 21/05/2025 ===

# ---- Description ----
  # This script takes NicheMapR outputs saved in the same directory 
    #  as a .csv input file, and calculates the average, median, 
    # minimum, and maximum values for each variable. It allows to choose
    # from different variable sets as explained in the "Set Input" 
    # section. If a variable set with snow variables is selected, it 
    # also counts the number of days in which FROST and SNOWFALL happen.

# ---- Libraries ----
library(dplyr)
library(tools)

# ---- Preload default variable sets ----
# IMPORTANT! These can all be safely preloaded. Variable sets of interest can be selected below, in "Set input"
  main_local <- c("TALOC", "RHLOC", "VLOC", "TSKYC", "POOLDEP", "PCTWET",  "DEW")
  main_ref <- c("TAREF", "RH", "VREF", "TSKYC", "POOLDEP", "PCTWET",  "DEW")
  snow_local <- c("TALOC", "RHLOC", "VLOC", "TSKYC","POOLDEP", "PCTWET",  "DEW", "FROST", "SNOWMELT", "SNOWFALL", "SNOWDEP")
  snow_ref <- c("TAREF", "RH", "VREF", "TSKYC","POOLDEP", "PCTWET",  "DEW", "FROST", "SNOWMELT", "SNOWFALL", "SNOWDEP")
  cycle <- c("POOLDEP", "PCTWET",  "DEW")

  day_local <- c("TALOC", "RHLOC", "VLOC", "SOLR", "TSKYC")
  day_ref <- c("TAREF", "RH",  "VREF", "SOLR", "TSKYC")
  no_day <- c()

  night_local <- c("TALOC", "RHLOC", "VLOC", "TSKYC")
  night_ref <- c("TAREF", "RH",  "VREF", "TSKYC")
  no_night <- c()

# ---- Set input ----
input_file <- "C:/.../input.csv" # Input file is the same as used to download data with NicheMapR, here it is used only for the name of each timeframe
output_file <- "C:/.../output.csv"

  # IMPORTANT! Select dataset and variables
  all_vars <- main_local
    # main_local  <- For variables at Ushyrt height
    # main_ref    <- For variables at reference height (1.2 m)
    # snow_local  <- For variables at Ushyrt height, including snow simulation
    # snow_ref    <- For variables at reference height (1.2 m), including snow simulation
    # cycle       <- For variables not included in the day/night cycle. 
  
  day_vars <- no_day # If using day/night differences, select "cycle" above
    # day_local   <- For variables at Ushyrt height
    # day_ref     <- For variables at reference height (1.2 m)
    # no_day      <- No day/night cycle
  night_vars <- no_night # If using day/night differences, select "cycle" above
    # night_local <- For variables at Ushyrt height
    # night_ref   <- For variables at reference height (1.2 m)  
    # no_night    <- No day/night cycle
  
# ---- Run the Variable Preparation Script ----
  # IMPORTANT! Run the whole remaining script without alterations
input_dir <- dirname(input_file)
csv_files <- list.files(path = input_dir, pattern = "\\.csv$", full.names = TRUE)

# Initialize list for all outputs 
all_outputs <- list()

# Loop over each CSV file 
for (file_path in csv_files) {
  # Read CSV
  df <- read.csv(file_path)

  # Skip files that don't contain expected columns
  if (!all(c("DAY", "MONTH", "YEAR", "ZEN") %in% names(df))) next
  
  # Extract TIMEFRAME from file name
  timeframe <- file_path_sans_ext(basename(file_path))
  
  # Create date column
  df$DATE <- as.Date(with(df, paste(DAY, MONTH, YEAR, sep = "/")), format = "%d/%m/%Y")
  
  # Initialize output list
  output_list <- list(TIMEFRAME = timeframe)
  
  # === Overall stats ===
  for (var in all_vars) {
    output_list[[paste0(var, ".avg")]] <- mean(df[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".med")]] <- median(df[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".max")]] <- max(df[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".min")]] <- min(df[[var]], na.rm = TRUE)
    
    # Add .day counts next to .min for specific variables
    if (var %in% c("FROST", "SNOWFALL", "SNOWDEP")) {
      count_days <- length(unique(df$DATE[df[[var]] > 0]))
      output_list[[paste0(var, ".day")]] <- count_days
    }
  }
  
  # Subset for Day and Night
  df_day <- df[df$ZEN < 90, ]
  df_night <- df[df$ZEN == 90, ]
  
  # Daytime stats 
  for (var in day_vars) {
    output_list[[paste0(var, ".avgD")]] <- mean(df_day[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".medD")]] <- median(df_day[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".maxD")]] <- max(df_day[[var]], na.rm = TRUE)
    if (var != "SOLR") {
      output_list[[paste0(var, ".minD")]] <- min(df_day[[var]], na.rm = TRUE)
    }
  }
  
  # Nighttime stats 
  for (var in night_vars) {
    output_list[[paste0(var, ".avgN")]] <- mean(df_night[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".medN")]] <- median(df_night[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".maxN")]] <- max(df_night[[var]], na.rm = TRUE)
    output_list[[paste0(var, ".minN")]] <- min(df_night[[var]], na.rm = TRUE)
  }
  
  # Convert to data frame and append
  output_df <- as.data.frame(output_list)
  all_outputs[[length(all_outputs) + 1]] <- output_df
}

# Combine all outputs into one dataframe
final_output <- bind_rows(all_outputs)
write.csv(final_output, file = output_file, row.names = FALSE)
