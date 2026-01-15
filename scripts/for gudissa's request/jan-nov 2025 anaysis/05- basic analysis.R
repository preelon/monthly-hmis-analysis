rm(list = ls())

#libraries
library(tidyverse)

# reading the required data
jan_nov_2025_hmis <- read_csv("data/processed/for gudissa's request/jan-nov-2025 hmis/jan-nov-zone-cleaned-pop-integrated-latest.csv")

unique(jan_nov_2025_hmis$month_year)

# total suspect, total cases, total confirmed cases, total death
jan_nov_2025_hmis |>
  filter(data_type %in% c("presumed", "tested")) |>
  #mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
                               #age_group %in% c("5 - 14", "15 - 29", 
                                               # "30 - 64", "65+") ~ "5 yrs & above",
                               #T ~ age_group)) |>
  summarise(suspect_cases = sum(value, na.rm = T), .groups = "drop")

# total tested
jan_nov_2025_hmis |>
  filter(data_type == "tested") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases 
jan_nov_2025_hmis |>
  filter(data_type == "positives") |>
  summarise(total_test = sum(value, na.rm = T))

# total cases (conf + presumed)
jan_nov_2025_hmis |>
  filter(data_type %in% c("positives", "presumed")) |>
  summarise(total_cases = sum(value, na.rm = T))

# total death
jan_nov_2025_hmis |>
  mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
                               age_group %in% c("5 - 14", "15 - 29", 
                                                "30 - 64", "65+") ~ "5 yrs & above",
                               T ~ age_group)) |>
  filter(outcome == "Mortality",
         department == "IPD") |>
  group_by(age_group) |>
  summarise(total_death = sum(value, na.rm = T))
