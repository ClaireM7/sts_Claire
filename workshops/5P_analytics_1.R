#' practice_5_analytics_1.R
#
# Series: Analytics 1
# Topic: Techniques for Temporal Data
# Lagged Variables, Means, and Lines-of-Best-Fit (Regression)
# Prof. Fraser

# Here are a series of practice exercises using nycflights,
# which will show up in Lesson 2 as examples of data communication

# Set working directory to main folder
setwd("/cloud/project")

# Task 0 #############################
# Load the dplyr, readr, and broom packages

library(dplyr)
library(readr)
library(broom)

# Task 1 #############################
# Load in flights, containing just year, month, day, arr_delay, carrier, and origin,
# and filtering to just JFK and La Guardia airports.
flights = read_csv("data/flights.csv")
flights %>% head

flights %>%
  select(year,month,day,arr_delay,carrier,origin) %>% 
  filter(origin %in% c('JFK','LGA'))

# Task 2 #############################
# Do flights coming from different airports of origin
# tend to have different arrival delays?


# Do flights coming from LGA 
# tend to have greater arrival time delays
# than flights coming from JFK?
# Find the overall bivariate effect of flying from LGA on arrival delays.

m1 = flights %>%
  lm(formula = arr_delay ~ origin)
summary(m1)

# flights from LGA arrive about 0.23 minutes later than flights from JFK 
# on average. While statistically significant, the difference is very small, 
# and airport of origin explains little of the variation in arrival delays.

# Task 3 ############################
# How does that effect vary over time? 
# Using group_by() from dplyr and tidy() from broom,
# get the effect of LGA for each month

effects = flights %>%
  group_by(month) %>%
  reframe(  lm(formula = arr_delay ~ origin) %>% tidy()  ) %>%
  filter(term == "originLGA")

effects

# Task 4 #########################################
# Visualize these effects over time
ggplot() +
  geom_col(data = effects, mapping = aes(x = month, y = estimate)) +
  labs(x = "Month", y = "Change in Arrival Time (Minutes)",
       title = "La Guardia Flights vs. JFK Flights (baseline)")

