# This script is prepared to integrate population data to the cleaned 
# HMIS data

rm(list = ls())

# libraries
library(tidyverse)
library(lubridate)
library(janitor)

# reading the required data
# 1. HMIS data


# 2.Shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

# lets project population number for the years 2017-2025 based on 
# 2022 pop number in the sf
geo_lookup_long <- geo_lookup |>
  mutate(pop_2021= round(pop_2022*(1.0266^-1),0),
         pop_2020= round(pop_2021*(1.0266^-1),0),
         pop_2019= round(pop_2020*(1.0266^-1),0),
         pop_2018= round(pop_2019*(1.0266^-1),0),
         pop_2017= round(pop_2018*(1.0266^-1),0),
         pop_2023= round(pop_2022*(1.0266^1),0),
         pop_2024= round(pop_2023*(1.0266^1),0),
         pop_2025= round(pop_2024*(1.0266^1),0))|>
  pivot_longer(cols= starts_with("pop"), 
               names_to = "year", 
               values_to = "population") |>
  mutate(year = as.numeric(gsub("pop_", "", year))) |>
  filter(year %in% c(2024:2025))


#lets left join the long shape file with the hmis
hmis_pop_data_integrated <- read_csv("data/processed/for_dashboard/jul-nov-hmis-zone-cleaned.csv") |>
  left_join(geo_lookup_long, by= c("region", "zone", "woreda", "year"))

data.frame(zones= unique(jul_nov_hmis$zone)) |>
  filter(!is.na(zones%in%geo_lookup$zone))
