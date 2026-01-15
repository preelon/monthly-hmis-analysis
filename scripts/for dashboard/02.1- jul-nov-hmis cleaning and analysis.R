# this script aims to perform common variable standardization and 
# regional geographic cleaning

rm(list = ls())

#libraries
library(tidyverse)
library(lubridate)
library(janitor) 
library(tictoc)
library(fuzzyjoin) 

# functions
source("functions/geog_cleaning_accessories.R")

#reading the required data
#1. hmis
july_nov_hmis <- read_csv("data/raw/for dashboard/jul-nov/combined-hmis-july-nov-2025.csv") |>
  janitor::clean_names() |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region)) |>
  mutate(zone = gsub("Health Office","", zone),
         zone = gsub("Zone","",zone),
         zone= gsub("City Administration","", zone),
         zone= gsub("Zone Health Department","", zone),
         zone= gsub("Health Department","", zone),
         zone= gsub("Health department","", zone),
         zone= gsub("Health Office","", zone),
         zone= gsub("Woreda","", zone),
         woreda = case_when(region== "Addis Ababa" ~ zone,
                            T ~ woreda))

# 2. geo look up for geographic cleaning
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#checking the periods for the hmis
unique(july_nov_hmis$period) 

#looking at the variables
names(july_nov_hmis)

#looking at the data and renaming it to data_type
unique(july_nov_hmis$data_type)

# correcting the age range obs as some of the ranges interpreted as dates
unique(july_nov_hmis$age_range)

july_nov_hmis <- july_nov_hmis |>
  mutate(age_range = case_when(age_range == "4-Jan" ~ "1 - 4",
                               age_range == "14-May" ~ "5 - 14",
                               T ~ age_range))

# checking the unique values for outcome and department
unique(july_nov_hmis$outcome)
unique(july_nov_hmis$department)
#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(july_nov_hmis$data_type)

#changing the data type to short names
july_nov_hmis <- july_nov_hmis |>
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
unique(july_nov_hmis$data_type) #corrected

#-----------------------------------------------------------------------------------------
#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(july_nov_hmis$period)

eth_months <- c("Meskerem", "Tikemet","Hidar","Tahsas",
                "Tir","Yekatit","Megabit","Miyaziya",
                "Ginbot","Sene","Hamle","Nehase")

# Step 2: extract month and year
july_nov_hmis <- july_nov_hmis %>%
  mutate(
    eth_month = str_extract(period, "[A-Za-z]+"),
    eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    eth_day   = 1 # the first day of the month
  )

#step 3 creating the respective greg months
greg_months <- c(1,2,3,4,5,6,7,8,9, 10, 11, 12) # approx Gregorian months

# step 4- eth to greg Conversion helper
eth_to_greg <- function(eth_year, eth_month_num, eth_day = 1) {
  greg_year <- ifelse(eth_month_num >= 1 & eth_month_num <= 4,
                      eth_year + 7,   # Meskerem–Tahsas → EC + 7
                      eth_year + 8)   # Tir–Pagume → EC + 8
  
  greg_months <- c(9,10,11,12,1,2,3,4,5,6,7,8,9)
  greg_month  <- greg_months[eth_month_num]
  
  as.Date(sprintf("%04d-%02d-%02d", greg_year, greg_month, eth_day))
}

# Apply the conversion to july_nov_hmis
july_nov_hmis <- july_nov_hmis %>%
  mutate(
    eth_month = word(period, 1),
    eth_year  = as.integer(word(period, -1)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))

#----------------------------------------------------------------------------------------
#georgaphic cleaning- regional
unique(july_nov_hmis$region)

#creating vector for region
regions <- c("Gambella Region", "Sidama Region","Oromia Region",
            "Afar Region", "South Ethiopia Region", "Tigray Region",
            "Somali Region","Central Ethiopian region", "Amhara Region",
            "South West Ethiopia Region", "Harari Region", 
            "Benishangul Gumuz Regional Health Bureau", 
            "Addis Ababa City Administration", "Dire Dawa City Administration")


#rename org unit name to region and cleaning regional names
july_nov_hmis_clean <- july_nov_hmis |>
  filter(region %in% regions) |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

unique(july_nov_hmis_clean$region)

#lets check if there are regions in the hmis that are not in the geo lookup
data.frame(region= unique(july_nov_hmis_clean$region)) |>
  filter(!region %in% unique(geo_lookup$region)) #0

#keeping only the cols i want
july_nov_hmis_clean <- july_nov_hmis_clean |>
  mutate(year= year(greg_date))|>
  select(region, zone, woreda,age_range, eth_month,eth_year, greg_date, 
         department, outcome, data_type, value) 

# creating greg month and greg year col
july_nov_hmis_clean <- july_nov_hmis_clean |>
  mutate(year = year(greg_date),
         month = month(greg_date, label = T))|>
  mutate(zone = gsub("Health Office","", zone),
         zone = gsub("Zone","",zone),
         zone= gsub("City Administration","", zone),
         zone= gsub("Zone Health Department","", zone),
         zone= gsub("Health Department","", zone),
         zone= gsub("Health department","", zone),
         zone= gsub("Health Office","", zone),
         zone= gsub("Woreda","", zone),
         woreda = case_when(region== "Addis Ababa" ~ zone,
                            T ~ woreda))

july_nov_hmis_clean <- july_nov_hmis_clean |>
  mutate(zone = case_when(region == "Addis Ababa" ~ "Region 14",
                          T ~ zone))

unique(july_nov_hmis_clean$zone)

# saving the dataset with claned regions
write_csv(july_nov_hmis_clean, "data/processed/for_dashboard/jul-nov-hmis-region-cleaned.csv")

# ----------------------------------------------------------------------



#saving the cleaned Tikimt hmis
write_csv(hmis_pop_data_integrated, "data/processed/tikimt-2024_2025_cleaned-with-pop.csv")
