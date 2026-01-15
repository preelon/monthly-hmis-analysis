rm(list = ls())

#libraries
library(tidyverse)

# reading the required data
past_5yrs_hmis <- read_csv("data/processed/past_5yrs_final.csv")

unique(past_5yrs_hmis$gregorian_year)

# total suspect, total cases, total confirmed cases, total death
past_5yrs_hmis |>
  filter(data_type %in% c("presumed", "tested")) |>
  #mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
  #age_group %in% c("5 - 14", "15 - 29", 
  # "30 - 64", "65+") ~ "5 yrs & above",
  #T ~ age_group)) |>
  summarise(suspect_cases = sum(value, na.rm = T), .groups = "drop")

# total tested
past_5yrs_hmis |>
  filter(data_type == "tested") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases 
past_5yrs_hmis |>
  filter(data_type == "positives") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases by year
past_5yrs_hmis |>
  filter(data_type == "positives") |>
  group_by(gregorian_year) |>
  summarise(total_confirmed = sum(value, na.rm = T))

# total cases (conf + presumed)
past_5yrs_hmis |>
  filter(data_type %in% c("positives", "presumed")) |>
  summarise(total_cases = sum(value, na.rm = T))

# total cases (conf + presumed) by year
past_5yrs_hmis |>
  filter(data_type %in% c("positives", "presumed")) |>
  group_by(gregorian_year) |>
  summarise(total_cases = sum(value, na.rm = T))

# malaria related-deaths
past_5yrs_hmis |>
  filter(data_type == "mortality") |>
  summarise(total_death = sum(value, na.rm = T)) #1860

# malaria related-deaths by year
past_5yrs_hmis |>
  filter(data_type == "mortality") |>
  group_by(gregorian_year) |>
  summarise(total_death = sum(value, na.rm = T))
  