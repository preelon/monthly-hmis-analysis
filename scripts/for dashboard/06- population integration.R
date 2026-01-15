# This script is prepared to integrate population data to the cleaned 
# HMIS data

rm(list = ls())

# libraries
library(tidyverse)
library(lubridate)
library(janitor)

# reading the required data
# 1. HMIS data
jul_nov_hmis_zone_cleaned <- read_csv("data/processed/for_dashboard/jul-nov-hmis-zone-cleaned-latest.csv")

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

# aggregating the shapefile pop
geo_lookup_long_agg <- geo_lookup_long |>
  group_by(region, zone, year) |>
  summarise(population = sum(population = sum(population, na.rm = T)))

# aggregating the hmis data at zonal level
jul_nov_hmis_zone_cleaned_agg <- jul_nov_hmis_zone_cleaned |>
  group_by(region, zone, age_range,eth_month,eth_year, greg_date,
           greg_month, greg_year,department, outcome,data_type) |>
  summarise(value= sum(value, na.rm = T),.groups = "drop")

#lets left join the long shape file with the hmis
hmis_pop_data_integrated <- jul_nov_hmis_zone_cleaned_agg |>
  left_join(geo_lookup_long_agg, by= c("region", "zone", 
                                       "greg_year" = "year"))


# lets re-check if there are unmatched zones
data.frame(zones= unique(jul_nov_hmis_zone_cleaned_agg$zone)) |>
  filter(is.na(zones%in%geo_lookup$zone))

# checking the national population number to see it is an acceptable number
hmis_pop_data_integrated |>
  distinct(region, zone, greg_year, population)|>
  group_by(greg_year) |>
  summarise(national_pop = sum(population, na.rm = TRUE)) #110500338

# removing regional level report from the hmis (those with zone NA), because
# regional level report equals the sum of the zonal
hmis_pop_data_integrated <- hmis_pop_data_integrated |>
  filter(!is.na(zone))|>
  #create a month-yar col
  mutate(
    month_year = format(greg_date, "%b-%Y")
  )

# saving the population aggregated hmis data
write_csv(hmis_pop_data_integrated, "data/processed/for_dashboard/jul-nov-zone-cleaned-pop-integrated-latest.csv")

unique(hmis_pop_data_integrated$zone)


