rm(list = ls())

# libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the Jan - Nov 2025 Hmis
# 1. all data elements without outcome
all_de_jan_nov <- read_csv("data/raw/for gudissa's request/jan_nov_2025_hmis/all data element Jan-Nov-no dim.csv") 

# 2. disease data elements with outcome
disease_outcome_jan_nov <- read_csv("data/raw/for gudissa's request/jan_nov_2025_hmis/disease data with outcome Jan-Nov 2025-no dim.csv")


# converting to longer form
# 1. all data elements
all_de_jan_nov_long  <-all_de_jan_nov |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value") |>
  select(region, period=periodname, 
         data_type, value)


# 2. disease data elements
disease_outcome_jan_nov_long <- disease_outcome_jan_nov |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value") |>
  select(region, period=periodname, 
         department,outcome, data_type, value)

# steps taken to bind the 2 datasets 
#STEP 1: Remove disease data elements from the all dataelements dataset 
disease_elements <- unique(disease_outcome_jan_nov_long$data_type)

all_dat_dde_extracted <- all_de_jan_nov_long %>% 
  filter(!data_type %in% disease_elements)


#STEP 2: Now bind the two datasets
final_hmis <- bind_rows(
  all_dat_dde_extracted,
  disease_outcome_jan_nov_long)

# saving the combined dataset
write_csv(final_hmis, "data/raw/for gudissa's request/jan_nov_2025_hmis/hmis-jan-nov-2025-no dim.csv")


