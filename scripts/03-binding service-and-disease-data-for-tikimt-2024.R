# This script is prepared to bind the service and disease data

rm(list=ls())

#libraries
library(tidyverse)
library(lubridate)

# loading the data
# 1. service data
service_dat <- read_csv("data/raw/service-data-tikemt-2024.csv") |>
  # lets creat outcome column with NA obs
  mutate(`Outcome (Morbidity, Mortality)`= NA)

# 2. disease data
disease_dat <- read_csv("data/raw/disease-data-tikimt-2024.csv")

# inspecting the data
str(service_dat)
str(disease_dat)
names(service_dat)
names(disease_dat)

# combine / stack the rows from the 2 datasets
combined_hmis <- bind_rows(disease_dat, service_dat)

# saving the combined dataset
write_csv(combined_hmis, "data/raw/combined-hmis-oct-2024-reg-only.csv")
