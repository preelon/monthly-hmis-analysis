rm(list = ls())

# libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the Jan - Nov 2025 Hmis
# 1. all data elements without outcome
hmis_past_5yrs <- read_csv("data/for mtr/past 5 yrs hmis.csv") 

# converting to longer form
# 1. all data elements
hmis_past_5yrs_long  <-hmis_past_5yrs |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value")


#standardizing the hmis
hmis_past_5yrs_long <- hmis_past_5yrs_long |>
  janitor::clean_names() |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))


#checking the periods for the hmis
unique(hmis_past_5yrs_long$period)  

#looking at the variables
names(hmis_past_5yrs_long)


# cleaning the data type to a shorter name
# 1. checking the data_types in the HMIS
unique(hmis_past_5yrs_long$data_type)

#changing the data type to short names
hmis_past_5yrs_long <- hmis_past_5yrs_long |>
  mutate(data_type = case_when(data_type %in% c("ESV-ICD11 1F40 - Malaria due to Plasmodium falciparum",
                                                "ESV-ICD11 1F44 - Other parasitologically confirmed malaria") ~ "pf_conf",
                               data_type== "ESV-ICD11 1F41 - Malaria due to Plasmodium vivax" ~ "pv_conf",
                               data_type== "MAL_Slides or RDT Positive" ~ "positives",
                               data_type== "ESV-ICD11 1F45 - Malaria without parasitological confirmation" ~ "presumed",
                               data_type== "MAL_Slides or RDT performed for malaria diagnosis" ~ "tested",
                               data_type== "ESV-ICD11 1F42 - Malaria due to Plasmodium malariae" ~ "pm_conf",
                               data_type== "ESV-ICD11 1F43 - Malaria due to Plasmodium ovale" ~ "po_conf",
                               data_type== "ESV-ICD11 1F40/1F41 -  Malaria due to Plasmodium falciparum associated with Malaria due to Plasmodium Vivax (Mixed Malaria)" ~ "mixed_conf",
                               TRUE ~ data_type))

#rechecking the data types
unique(hmis_past_5yrs_long$data_type) #corrected

#-----------------------------------------------------------------------------------------
#lets change the period to gregorean calendar
unique(hmis_past_5yrs_long$period)

#eth to greg Conversion helper
hmis_past_5yrs_long <-hmis_past_5yrs_long %>%
  mutate(
    gregorian_year = as.numeric(period) + 8
  )


# checking the unique greg_years
unique(hmis_past_5yrs_long$gregorian_year)

# saving the hmis for geographic cleaning
write_csv(hmis_past_5yrs_long, "data/processed/for mtr/hmis_2021_2025_cleaned.csv")

#----------------------------------------------------------------------------------------