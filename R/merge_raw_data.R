# R/merge_raw_nasa.R
# Reproducible ingestion & merging of 4 NASA GLDAS-2.0 daily parameter files (1960–2014)

library(dplyr)
library(readr)

merge_nasa_gldas <- function(
    raw_dir  = "data-raw",
    out_path = "data/central_vietnam_clean.csv"
) {
  if (!dir.exists(raw_dir)) {
    stop("Raw NASA data folder not found at: ", raw_dir,
         "\nPlace the 4 NASA GLDAS CSV files inside 'data-raw/' to re-run from scratch.")
  }
  
  # Auto-detect the 4 variable files inside raw_dir
  rain_file  <- list.files(raw_dir, pattern = "Rainf_f_tavg.*19600101.*\\.csv$", full.names = TRUE)[1]
  tair_file  <- list.files(raw_dir, pattern = "Tair_f_tavg.*19600101.*\\.csv$",  full.names = TRUE)[1]
  wind_file  <- list.files(raw_dir, pattern = "Wind_f_tavg.*19600101.*\\.csv$",  full.names = TRUE)[1]
  solar_file <- list.files(raw_dir, pattern = "SWdown_f_tavg.*19600101.*\\.csv$", full.names = TRUE)[1]
  
  if (any(is.na(c(rain_file, tair_file, wind_file, solar_file)))) {
    stop("One or more NASA GLDAS parameter CSVs are missing in: ", raw_dir)
  }
  
  # Read all 4 CSVs (skipping the 8 NASA metadata header rows)
  rain  <- read_csv(rain_file,  skip = 8, show_col_types = FALSE)
  tair  <- read_csv(tair_file,  skip = 8, show_col_types = FALSE)
  wind  <- read_csv(wind_file,  skip = 8, show_col_types = FALSE)
  solar <- read_csv(solar_file, skip = 8, show_col_types = FALSE)
  
  colnames(rain)  <- c("Date", "Rain_raw")
  colnames(tair)  <- c("Date", "Temp_K")
  colnames(wind)  <- c("Date", "wind_ms")
  colnames(solar) <- c("Date", "Solar_Wm2")
  
  # Merge, filter sentinel values, convert physical units, and add seasonal/era strata
  vietnam_clean <- rain %>%
    inner_join(tair,  by = "Date") %>%
    inner_join(wind,  by = "Date") %>%
    inner_join(solar, by = "Date") %>%
    filter(Rain_raw != -9999, Temp_K != -9999, wind_ms != -9999, Solar_Wm2 != -9999) %>%
    mutate(
      Date       = as.Date(trimws(Date)),
      Year       = as.integer(format(Date, "%Y")),
      Month      = as.integer(format(Date, "%m")),
      Precip_mm  = Rain_raw * 86400,     # kg/m^2/s -> mm/day
      Temp_C     = Temp_K - 273.15,      # Kelvin -> Celsius
      Season     = ifelse(Month %in% 9:12, "Typhoon / Wet (Sep-Dec)", "Drier Season (Jan-Aug)"),
      Era        = ifelse(Year < 1988, "1960-1987 (Early)", "1988-2014 (Recent)"),
      is_wet_day = as.integer(Precip_mm > 0)
    ) %>%
    arrange(Date) %>%
    select(Date, Year, Month, Season, Era, Precip_mm, Temp_C, wind_ms, Solar_Wm2, is_wet_day)
  
  stopifnot(nrow(vietnam_clean) >= 18250)
  
  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  write_csv(vietnam_clean, out_path)
  message("Saved ", out_path, " (", nrow(vietnam_clean), " rows)")
  invisible(vietnam_clean)
}