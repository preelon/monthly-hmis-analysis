# This script is prepared to bind the service and disease data

rm(list=ls())

#libraries
library(tidyverse)
library(lubridate)

# loading the data
# 1. all data element
all_dat_element <- read_csv("data/raw/for dashboard/all-data-elements-by-sex-and-age(jul-oct).csv") |>
  select(-Numerator, -Denominator, -Factor, -Multiplier,-Divisor)

# 2. disease data with outcme
disease_dat_outcome <- read_csv("data/raw/for dashboard/disease-data-elements-with-outcome(jul-oct).csv") |>
  #removing value and other unnecessary column from the dataset
  select(-Numerator, -Denominator, -Factor, -Multiplier,-Divisor)

#STEP 1: Remove disease elements from dataset A
disease_elements <- unique(disease_dat_outcome$Data)

all_dat_clean <- all_dat_element %>% 
  filter(!Data %in% disease_elements)

#STEP 2: Clean disease dataset and keep outcome-specific values
disease_clean <- disease_dat_outcome %>%
  select(Data, `Organisation unit`, 
         `Age in years (<1, 1-4, 5-14, 15-29, 30-64, 65+)`,
         Sex, Period, `Outcome (Morbidity, Mortality)`, Value,
         `Departments OPD/IPD Categories`)

#STEP 3: Now bind the two datasets
final_hmis <- bind_rows(
  all_dat_clean,
  disease_clean
)

# saving the combined dataset
write_csv(final_hmis, "data/raw/for dashboard/combined-hmis-july-oct-2025.csv")
