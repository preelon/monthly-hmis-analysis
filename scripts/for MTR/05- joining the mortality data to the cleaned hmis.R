rm(list = ls())

# libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the data
# 1. morbidity data
past_5yrs_hmis <- read_csv("data/processed/for mtr/past_5yrs_hmis_pop_integrated.csv")

# 2. mortality data
past_5yrs_hmis_mortality <- read_csv("data/processed/for mtr/past_5yrs_mortality_data.csv")


# left joining the 2 dataset to integrate mortality column
past_5yrs_hmis_fin <- past_5yrs_hmis |>
  left_join(past_5yrs_hmis_mortality, by = c("region",
                                             "gregorian_year"))

# changing the data_type col to wide form and integrate the mortality
# column to the data type
past_5yrs_hmis_fin <- past_5yrs_hmis_fin |>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  pivot_longer(cols = c("mixed_conf","pf_conf", "pm_conf",
                        "po_conf", "positives", "tested", "pv_conf",
                        "presumed", "mortality"),
               names_to = "data_type",
               values_to = "value")

# saving the joined dataset
write_csv(past_5yrs_hmis_fin, "data/processed/past_5yrs_final.csv")
