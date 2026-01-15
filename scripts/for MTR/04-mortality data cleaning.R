rm(list = ls())

#libraries
library(tidyverse)
library(janitor)

#reading the required data
past_hmis_mortality <- read_csv("data/for mtr/past 5yrs mortality data.csv")

# 2. Shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")


#changing to a log format
past_hmis_mortality_long <- past_hmis_mortality |>
  pivot_longer(cols = c("2013","2014","2015","2016","2017"),
               names_to = "period",
               values_to = "mortality")

#standardizing the hmis
past_hmis_mortality_long <- past_hmis_mortality_long |>
  janitor::clean_names() |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

# checking if there are unmatched regional names
data.frame(regions= unique(past_hmis_mortality_long$region)) |>
  filter(!regions %in% unique(geo_lookup$region)) # 0

#lets change the period to gregorean calendar
unique(past_hmis_mortality_long$period)

#eth to greg Conversion helper
past_hmis_mortality_long <-past_hmis_mortality_long %>%
  mutate(
    gregorian_year = as.numeric(period) + 8
  )

# checking the unique greg_years
unique(past_hmis_mortality_long$gregorian_year)

# saving the mortality data
write_csv(past_hmis_mortality_long, "data/processed/for mtr/past_5yrs_mortality_data.csv")
