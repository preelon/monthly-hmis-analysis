# This script is prepared to bind the service and disease data

rm(list=ls())

#libraries
library(tidyverse)
library(lubridate)

# loading the data
# 1. service data
service_dat <- read_csv("data/raw/service data july-oct reg only.csv") |>
  # lets creat outcome column with NA obs
  mutate(`Outcome (Morbidity, Mortality)`= NA)

# 2. disease data
disease_dat <- read_csv("data/raw/disease data july-oct reg only.csv")

# inspecting the data
str(service_dat)
str(disease_dat)
names(service_dat)
names(disease_dat)

# combine / stack the rows from the 2 datasets
combined_hmis <- bind_rows(disease_dat, service_dat)

# saving the combined dataset
write_csv(combined_hmis, "data/raw/combined-hmis-july-oct-2025-reg-only.csv")
