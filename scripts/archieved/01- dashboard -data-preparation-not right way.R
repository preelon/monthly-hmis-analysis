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
  select(-Value, -Numerator, -Denominator, -Factor, -Multiplier,-Divisor)


# inspecting the data
str(all_dat_element)
str(disease_dat_outcome)
names(all_dat_element)
names(disease_dat_outcome)

# Left joining the 2 datasets
joined_hmis <- all_dat_element |>
  left_join(disease_dat_outcome, by = c("Data", 
            "Age in years (<1, 1-4, 5-14, 15-29, 30-64, 65+)",
            "Organisation unit",
            "Sex",
            "Period"))

#in the joined dataset I saw that there are repeated rows 
#lets identify if there are duplicates in the disease_dat_outcome
disease_dat_outcome %>%
  count(Data, `Age in years (<1, 1-4, 5-14, 15-29, 30-64, 65+)`,
        Sex, Period, `Organisation unit`) %>%
  filter(n > 1) # I got 2029 duplicate rows

#Creating a unique identifier and summarise
disease_dat_outcome_unique <- disease_dat_outcome %>%
  group_by(Data, `Age in years (<1, 1-4, 5-14, 15-29, 30-64, 65+)`, Sex, Period, `Organisation unit`) %>%
  summarise(outcome = paste(unique(`Outcome (Morbidity, Mortality)`), collapse = "; "),
            department = paste(unique(`Departments OPD/IPD Categories`), collapse = "; "),
            .groups = "drop")

# saving the combined dataset
write_csv(joined_hmis, "data/raw/for dashboard/combined-hmis-july-oct-2025.csv")
