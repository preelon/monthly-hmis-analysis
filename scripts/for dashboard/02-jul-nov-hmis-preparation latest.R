rm(list = ls())

# libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the dat
# 1. all data elements with out outcome and department
all_jul_nov_2025 <- read_csv("data/raw/for dashboard/jul-nov/all_data_elements.csv")

# 2. disease data elements with outcome and department
disease_jul_nov_2025 <- read_csv("data/raw/for dashboard/jul-nov/disease_data_additional_dim_jul_nov_2025.csv")

# converting to loger form
# 1. all data elements
all_jul_nov_2025_long  <- all_jul_nov_2025 |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value") |>
  select(region, zone, woreda, period=periodname, 
         age_range, data_type, value)

# 2. disease data elements
disease_jul_nov_2025_long <- disease_jul_nov_2025 |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value") |>
  select(region, zone, woreda, period=periodname, 
         age_range, department,outcome, data_type, value)

# steps taken to bind the 2 datasets 
#STEP 1: Remove disease data elements from the all dataelements dataset 
disease_elements <- unique(disease_jul_nov_2025_long$data_type)

all_dat_dde_extracted <- all_jul_nov_2025_long %>% 
  filter(!data_type %in% disease_elements)


#STEP 2: Now bind the two datasets
final_hmis <- bind_rows(
  all_dat_dde_extracted,
  disease_jul_nov_2025_long)

# saving the combined dataset
write_csv(final_hmis, "data/raw/for dashboard/jul-nov/combined-hmis-july-nov-2025.csv")
