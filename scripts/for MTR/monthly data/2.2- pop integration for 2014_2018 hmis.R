# This script is prepared to integrate population data to the cleaned 
# HMIS data

rm(list = ls())

# libraries
library(tidyverse)
library(lubridate)
library(janitor)

# reading the required data
# 1. HMIS data
monthly_2014_2018 <- read_csv("data/processed/for mtr/hmis_2014_2018_monthly_cleaned.csv")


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
         pop_2025= round(pop_2024*(1.0266^1),0),
         pop_2026= round(pop_2025*(1.0266^1),0))|>
  pivot_longer(cols= starts_with("pop"), 
               names_to = "year", 
               values_to = "population") |>
  mutate(year = as.numeric(gsub("pop_", "", year))) |>
  filter(year %in% c(2021:2026))

# aggregating the shapefile pop
geo_lookup_long_agg <- geo_lookup_long |>
  group_by(region,year) |>
  summarise(population = sum(population = sum(population, na.rm = T)))

# aggregating the hmis data at regional level
monthly_2014_2018_agg <- monthly_2014_2018 |>
  group_by(region,eth_year, eth_month,  greg_date, greg_month, greg_year, data_type) |>
  summarise(value= sum(value, na.rm = T),.groups = "drop")

#lets left join the long shape file with the hmis
monthly_2014_2018_pop_integrated <- monthly_2014_2018_agg |>
  left_join(geo_lookup_long_agg, by= c("region", 
                                       "greg_year" = "year"))


# checking the national population number to see it is an acceptable number
monthly_2014_2018_pop_integrated |>
  distinct(region, greg_year, population)|>
  group_by(greg_year) |>
  summarise(national_pop = sum(population, na.rm = TRUE)) #110500338


# saving the population integrated hmis data
write_csv(monthly_2014_2018_pop_integrated, "data/processed/for mtr/monthly_hmis_2014_2018_pop_integrated.csv")



