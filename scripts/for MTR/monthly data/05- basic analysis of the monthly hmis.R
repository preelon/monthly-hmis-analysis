rm(list = ls())

#libraries
library(tidyverse)

# reading the required data
monthly_hmis_2014_2017 <- read_csv("data/processed/for mtr/2014_2017_monthly_hmis_fin_for_analysis.csv")

unique(monthly_hmis_2014_2017$greg_year)
unique(monthly_hmis_2014_2017$nsp_year)

# total suspect, total cases, total confirmed cases, total death
monthly_hmis_2014_2017 |>
  filter(data_type %in% c("presumed", "tested")) |>
  #mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
  #age_group %in% c("5 - 14", "15 - 29", 
  # "30 - 64", "65+") ~ "5 yrs & above",
  #T ~ age_group)) |>
  summarise(suspect_cases = sum(value, na.rm = T), .groups = "drop")

# total tested
monthly_hmis_2014_2017 |>
  filter(data_type == "tested") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases 
monthly_hmis_2014_2017 |>
  filter(data_type == "positives") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases by year
monthly_hmis_2014_2017 |>
  filter(data_type == "positives") |>
  group_by(nsp_year) |>
  summarise(total_confirmed = sum(value, na.rm = T))

# total cases (conf + presumed)
monthly_hmis_2014_2017 |>
  filter(data_type %in% c("positives", "presumed")) |>
  summarise(total_cases = sum(value, na.rm = T))

# total cases (conf + presumed) by year
monthly_hmis_2014_2017 |>
  filter(data_type %in% c("positives", "presumed")) |>
  group_by(nsp_year) |>
  summarise(total_cases = sum(value, na.rm = T))

# malaria related-deaths
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality") |>
  summarise(total_death = sum(value, na.rm = T)) #1860

# malaria related-deaths by year
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality") |>
  group_by(nsp_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth year
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality") |>
  group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2015 EFY)
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2014 & eth_month >= 11) |
      (eth_year == 2015 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2016 EFY)
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2015 & eth_month >= 11) |
      (eth_year == 2016 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2017 EFY)
monthly_hmis_2014_2017 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2016 & eth_month >= 11) |
      (eth_year == 2017 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# incidence
x <- monthly_hmis_2014_2017 |>
  filter(data_type == "positives") |>
  group_by(nsp_year) |>
  summarise(total_pop = first(population))
