# test.R

library(dplyr)
library(readr)
library(lubridate)

path = "data/air_quality/air_quality.csv"

# Option 1: Load it all in, using a ton of RAM
data = read_csv(path)

# Option 2: Grab the first 1000 rows
data = read_csv(path, n_max = 1000)

# Option 3: Randomly Sample 1000 rows 
data = read_csv(path) %>%
  sample_n(size = 1000)

# Check the range of your variables to find weird stuff
data %>% 
  summary()

data$pollutant %>% unique()


stat = data %>% 
  # Get the year
  mutate(year = lubridate::year(lubridate::as_datetime(datetime))) %>%
  # I only want AQI
  filter(unit == "AQI") %>%
  # I only want REAL values
  filter(value >= 0) %>%
  # For each air quality sensor and year,
  group_by(aqs_id_full, year) %>%
  summarize(
    mean = mean(value, na.rm = TRUE)
  )

# Remove from environment
remove(data)

# Now do it for real on entire dataset
read_csv(path) %>%
  # Get the year
  mutate(year = lubridate::year(lubridate::as_datetime(datetime))) %>%
  # I only want AQI
  filter(unit == "AQI") %>%
  # I only want REAL values
  filter(value >= 0) %>%
  # For each air quality sensor and year,
  group_by(aqs_id_full, year) %>%
  summarize(
    mean = mean(value, na.rm = TRUE)
  ) %>%
  write_csv(file = "mydata.csv")

# Remove from environment
remove(data)

gc() # clear the cache
