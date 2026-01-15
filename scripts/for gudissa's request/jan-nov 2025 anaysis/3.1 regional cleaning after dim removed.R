# this script aims to clean regional names

rm(list = ls())

#libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the required file
# 1. HMIS file
jan_nov_hmis <- read_csv("data/processed/for gudissa's request/jan-nov-2025 hmis/2. jan_nov_hmis_general_cleaning_completed-no dim.csv")

# 2. Shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#georgaphic cleaning- regional
unique(jan_nov_hmis$region)

# checking if there are unmatched regional names
data.frame(regions= unique(jan_nov_hmis$region)) |>
  filter(!regions %in% unique(geo_lookup$region)) # 0

# there are no unmatched regions so lets proceed to zonal 
# cleaning on the next script