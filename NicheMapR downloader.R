# NicheMapR Downloader
# Script by Joaquim Filipe Faria (jfpfaria@gmail.com)
# Last updated 21/05/2025

# ---- Description ----
  # This script uses the NicheMapR package to download microclimatic data
    # for the specified coordinates and date interval. It uses a loop
    # function to automatically download and save data for multiple
    # coordinates/date interval sets specified from a .csv file. It also
    # appends 3 columns to the regular NicheMapR output, with the day,
    # month, and year for each row.

# ---- NicheMapR ----
  # NicheMapR is a suite of programs for the R environment that compute
    # fundamental physical and chemical constraints on living things. 
    # It aims at asking the general question: Can an organism complete its
    # life cycle in a particular place and time, without overheating, 
    # desiccating or starving?
  # LINK: https://mrke.github.io/
  # CITATION: Kearney, M.R. and Porter, W.P. (2020), NicheMapR – an R 
    # package for biophysical modelling: the ectotherm and Dynamic Energy
    # Budget models. Ecography, 43: 85-96. https://doi.org/10.1111/ecog.04680

# ---- NicheMapR Package Install ----
# IMPORTANT! The 4 lines below are only required for the 1st-time installation of the packages in the device
  # library("devtools")
  # devtools::install_github("mrke/NicheMapR", dependencies=TRUE)
  # get.global.climate(folder="D:/More Documents/Bio Tools/Global Climate Database")
  # devtools::install_github('ilyamaclean/microclima')

library("NicheMapR")
library("microclima")

# ---- IMPORTANT NOTES ----
  # Under file_path, change the path to the intended directory for the CSV files
  # Output will also be saved to the same directory
  # If interested in snow and snow-related variables, make sure "snowmodel = 1" under the micro_ncep function
  # If organism operates at a height different from 0.01 m (1 cm), make sure "Usrhyt = x" under the micro_ncep function, where x equals the operating height of the organism in meters

# ---- Set input file ----
# Input requires a CSV file with the following columns:
  # lat <- latitude
  # lon <- longitude
  # dstart <- start date of target timeframe (DD/MM/YY)
  # dfinish <- end date of target timeframe (DD/MM/YY)
  # name <- name for the output csv, including ".csv"
input <- read.csv("C:/.../input.csv")

# ---- Run the Package and Download Data ----

# Loop through input requests, download climate data, and save to CSV
for (i in seq_len(nrow(input))) {
  # Extract location and date range
  loc <- c(input$lon[i], input$lat[i])
  dstart <- input$dstart[i]
  dfinish <- input$dfinish[i]
  elev <- input$elev[i]
  file_name <- input$name[i]
  file_path <- paste0("path", file_name) # IMPORTANT! Set correct file path
  
  # Run microclimate model
  micro <- micro_ncep(loc = loc, dstart = dstart, dfinish = dfinish, snowmodel = 1) # IMPORTANT! Select snow (1) or not (0)
  metout <- as.data.frame(micro$metout)
  
  # Extract initial year from dstart
  initial_year <- as.integer(format(as.Date(dstart, format = "%d/%m/%Y"), "%Y"))
  
  # Process DOY to get DAY, MONTH, YEAR
  current_year <- initial_year
  previous_doy <- NA
  years <- integer(nrow(metout))
  dates_vec <- as.Date(rep(NA, nrow(metout)))
  
  for (j in seq_len(nrow(metout))) {
    doy <- metout$DOY[j]
    
    # Increment year if DOY resets to 1
    if (!is.na(previous_doy) && doy == 1 && previous_doy > 1) {
      current_year <- current_year + 1
    }
    
    # Check if current year is leap year
    is_leap <- (current_year %% 4 == 0 & current_year %% 100 != 0) | (current_year %% 400 == 0)
    max_doy <- ifelse(is_leap, 366, 365)
    
    if (doy > max_doy) {
      stop(paste("Invalid DOY", doy, "for year", current_year))
    }
    
    years[j] <- current_year
    dates_vec[j] <- as.Date(doy - 1, origin = paste0(current_year, "-01-01"))
    previous_doy <- doy
  }
  
  # Extract DAY and MONTH from the full date
  days <- as.integer(format(dates_vec, "%d"))
  months <- as.integer(format(dates_vec, "%m"))
  
  # Rebuild dataframe with new columns at positions 2–4
  metout <- cbind(
    metout[, 1, drop = FALSE],  # DOY
    DAY = days,
    MONTH = months,
    YEAR = years,
    metout[, -1, drop = FALSE]  # Remaining columns
  )
  
  # Save to CSV
  write.csv(metout, file = file_path, row.names = FALSE)
  cat("Saved:", file_path, "\n")
}

