# describe.R

# A function that takes in a folder path,
# and for each file,
# opens the file with read_csv(), read_rds(), or read_sf(),
# depending on file type, 
# and glimpse()s the file.
# Returns something like
# read_csv("data/boston_social_infra/boston_census_data.csv", show_col_types = FALSE) %>% glimpse()
# Rows: 73
# Columns: 16
# $ cell                        <chr> "Cell 100", "Cell 106", "Cell 107", "Cell 108", "C…
# $ neighborhood                <chr> "Dorchester", "Mission Hill", "Roxbury", "Roxbury"…
# $ pop_density                 <dbl> 0.0, 8367.8, 9356.9, 7430.3, 6779.8, 6051.0, 0.0, …
# $ pop_women                   <dbl> 40.9, 57.0, 52.4, 52.3, 47.6, 49.2, 45.8, 50.5, 59…
# $ pop_white                   <dbl> 54.9, 60.3, 47.2, 20.4, 25.4, 54.7, 56.0, 36.0, 61…
# $ pop_black                   <dbl> 20.7, 16.5, 25.9, 51.7, 52.2, 25.9, 17.5, 12.7, 13…
# $ pop_natam                   <dbl> 0.4, 0.2, 0.3, 1.6, 0.8, 0.2, 0.2, 1.1, 0.2, 0.2, …
# $ pop_asian                   <dbl> 15.8, 16.6, 15.3, 5.1, 4.1, 9.2, 16.1, 26.8, 17.9,…
# $ pop_pacific                 <dbl> 0.0, 0.0, 0.1, 0.0, 0.0, 0.0, 0.0, 0.0, 0.1, 0.4, …
# $ pop_hisplat                 <dbl> 46.0, 10.6, 17.7, 29.0, 24.9, 19.2, 32.5, 33.6, 10…
# $ pop_some_college            <dbl> 6.3, 5.8, 9.2, 14.2, 14.1, 10.8, 9.0, 9.3, 3.9, 6.…
# $ median_income               <dbl> 60279.0, 48611.2, 40614.0, 32497.1, 42493.3, 70202…
# $ income_inequality           <dbl> 0.522, 0.466, 0.506, 0.538, 0.499, 0.504, 0.513, 0…
# $ pop_unemployed              <dbl> 4.5, 9.9, 11.7, 12.0, 9.2, 8.8, 6.8, 7.8, 10.6, 15…
# $ median_monthly_housing_cost <dbl> 1840.0, 1768.2, 1408.5, 1059.1, 1231.3, 1435.8, 14…
# $ pop_age_65_plus             <dbl> 6.2, 22.0, 8.8, 9.7, 10.1, 8.9, 8.5, 6.8, 17.5, 11…


# describe_folder.R
describe_folder <- function(folder_path) {
  library(readr)
  library(dplyr)
  library(sf)
  library(tools)
  library(glue)
  
  files <- list.files(folder_path, full.names = TRUE)
  
  for (file in files) {
    cat("\n-----------------------------\n")
    
    if (dir.exists(file)) {
      cat(glue("'{file}' is a folder. Skipping.\n"))
      next
    }
    
    ext <- file_ext(file)
    
    if (ext == "csv") {
      cmd <- glue('read_csv("{file}", show_col_types = FALSE) %>% glimpse()')
      cat(cmd, "\n")
      tryCatch({
        read_csv(file, show_col_types = FALSE) %>% glimpse()
      }, error = function(e) cat("Error reading CSV:", e$message, "\n"))
      
    } else if (ext == "rds") {
      cmd <- glue('read_rds("{file}") %>% glimpse()')
      cat(cmd, "\n")
      tryCatch({
        read_rds(file) %>% glimpse()
      }, error = function(e) cat("Error reading RDS:", e$message, "\n"))
      
    } else if (ext %in% c("geojson", "shp")) {
      cmd <- glue('read_sf("{file}") %>% glimpse()')
      cat(cmd, "\n")
      tryCatch({
        read_sf(file) %>% glimpse()
      }, error = function(e) cat("Error reading spatial file:", e$message, "\n"))
      
    } else {
      cat(glue("Skipping unsupported file type: '{file}'\n"))
    }
  }
}

describe_folder(folder_path = "data/committees")
