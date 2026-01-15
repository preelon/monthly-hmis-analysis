# this script aims to clean zonal names

rm(list = ls())

#libraries
library(tidyverse)
library(janitor)
library(lubridate)

#functions
source("functions/geog_cleaning_accessories.R")

# reading the required file
# 1. HMIS file
jul_nov_hmis <- read_csv("data/processed/for_dashboard/jul_nov_hmis_general_cleaning_completed-latest.csv")

# Robe town as a zone i tried to correct in the preprocessed excel
# but didn't work, so I did it here
jul_nov_hmis <- jul_nov_hmis |>
  mutate(zone = case_when(zone == "Robe Town" ~ "Bale",
                          TRUE ~ zone)) |>
  mutate(zone= case_when(zone == 6 ~ "Zone 6",
                         TRUE ~ zone))

# saving the document to incorporate the changes for the zone cleaning
write_csv(jul_nov_hmis, "data/processed/for_dashboard/jul_nov_hmis_general_cleaning_completed-latest.csv")

# 2. shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

# lets see how many of the zones are not matched to the shapefile
data.frame(zones= unique(jul_nov_hmis$zone)) |>
  filter(!zones %in% geo_lookup$zone) #109

# lets try using Amir's function

# path for the file with reference region, zone, woreda, and kebele names  
ref_path = "data/processed/eth_shape_file_updated.csv"

# path for the raw data to be cleaned
dat_path = "data/processed/for_dashboard/jul_nov_hmis_general_cleaning_completed-latest.csv"

# path for pre-processed zone matches  
pre_path = "data/preprocessed/zone_names_corrected.csv"

# path for output cleaned data  
out_path = "data/processed/for_dashboard/jul-nov-hmis-zone-cleaned-latest.csv"

# clean the zonal names
zclean <- zone_clean(dat_path,
                     pre_path,
                     ref_path,
                     out_path,
                     tol = 0.15,
                     sorter = TRUE) # 1 unmatched zone, zone 6



# save unmatched names for further inclusion in the pre-processed file
write_csv(zclean$not_matched, 
          "data/processed/for_dashboard/unmatched_zones_jul_nov_latest.csv") #3 zones unmatched

# save candidate names to be considered when including in the pre-processed file
write_csv(zclean$candidates, 
          "data/processed/for_dashboard/candidate_zones_jul_nov-latest.csv")

# NOTE- at this point I have 12 unmatched. yet those are the regional level reports
# and the zone 6 from Afar which is not in the shapefile, so i let them be

