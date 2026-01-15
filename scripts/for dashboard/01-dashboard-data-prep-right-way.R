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

#STEP 1: Remove disease elements from diseaseonly dataset 
disease_elements <- unique(disease_dat_outcome$Data)

#extracting dde(disease data elements) from the all data element dataset
all_dat_dde_extracted <- all_dat_element %>% 
  filter(!Data %in% disease_elements)


#STEP 3: Now bind the disease data and all dat dde extracted dataset 
final_hmis <- bind_rows(
  all_dat_dde_extracted,
  disease_dat_outcome
)

# saving the combined dataset
write_csv(final_hmis, "data/raw/for dashboard/combined-hmis-july-oct-2025.csv")
