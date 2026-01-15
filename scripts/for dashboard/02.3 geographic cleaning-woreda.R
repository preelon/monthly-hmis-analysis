# this script is prepared to perform woreda cleaning

rm(list = ls())

# libraries
library(tidyverse)
library(lubridate)
library(fuzzyjoin)

#functions
source("functions/geog_cleaning_accessories.R")

# required dataset
# lets see how many woreda names are currently unmatched
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")
hmis_jul_nov <- read_csv("data/processed/for_dashboard/jul-nov-hmis-zone-cleaned.csv")


# lets filter out those woredas with NA value
hmis_jul_nov_no_na <- hmis_jul_nov |>
  filter(!is.na(value)) |>
  filter(value > 0)

# performing general standardizations to the woreda name
hmis_jul_nov_no_na <- hmis_jul_nov_no_na |>
  mutate(woreda = gsub("woreda", "", woreda),
         woreda = gsub("Woreda", "", woreda),
         woreda = gsub("Sub City", "", woreda),
         woreda = gsub("Administration", "", woreda),
         woreda = gsub(" Health Office", "", woreda),
         woreda = gsub("City Admin", "", woreda),
         woreda = gsub("Health Unit", "", woreda),
         woreda = gsub("worda", "", woreda),
         woreda = gsub("Sub-City", "", woreda),
         woreda = gsub("Kentiba", "", woreda),
         woreda = gsub("health department", "", woreda))

# saving the hmis with no NA and 0 value for woreda level cleaning
write_csv(hmis_jul_nov_no_na, "data/processed/for_dashboard/jul-nov-hmis-zone-cleaned_no_zero.csv")

#-------------------------------------------------------------------------


# path for the file with reference region, zone, woreda names  
ref_path = "data/processed/eth_shape_file_updated.csv"

# path for the raw data to be cleaned
dat_path = "data/processed/for_dashboard/jul-nov-hmis-zone-cleaned_no_zero.csv"

# path for pre-processed zone matches  
pre_path = "data/preprocessed/woreda_names_corrected.csv"

# path for output cleaned data  
out_path = "data/processed/for_dashboard/jul-nov-hmis-woreda-cleaned.csv"


# lets check how many woredas are currently unmatched
data.frame(woreda = unique(hmis_jul_nov_no_na$woreda)) |>
  filter(!is.na(woreda %in% geo_lookup$woreda)) #1901

# lets use Amir's function for the cleaning
wclean <- woreda_clean(dat_path,
                       pre_path,
                       ref_path,
                       out_path,
                       tol = 0.15,
                       sorter = TRUE)

# save unmatched names for further inclusion in the pre-processed file
write_csv(wclean$not_matched, 
          "data/processed/for_dashboard/unmatched_woreda_jul_nov.csv") #1222

# save candidate names to be considered when including in the pre-processed file
write_csv(wclean$candidates, 
          "data/processed/for_dashboard/candidate_woreda_jul_nov.csv")


#  since the unmatched woredas are over 1000 i decided to put it to rest
# and proceed the dashboard with zonal level