rm(list = ls())

#libraries
library(tidyverse)
library(lubridate)

#reading the required data
#hmis
july_oct_hmis <- read_csv("data/raw/for dashboard/combined-hmis-july-oct-2025.csv") |>
  janitor::clean_names() 

#checking the periods for the hmis
unique(july_oct_hmis$period) 

#geo look up for geographic cleaning
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#looking at the variables
names(july_oct_hmis)

#looking at the data and renaming it to data_type
unique(july_oct_hmis$data)

# renaming the columns in a clear way
july_oct_hmis  <- july_oct_hmis |>
  rename(data_type = data,
         age_range = age_in_years_1_1_4_5_14_15_29_30_64_65,
         dept = departments_opd_ipd_categories,
         out_come = outcome_morbidity_mortality,
         org_unit = organisation_unit)

names(july_oct_hmis)

#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(july_oct_hmis$data_type)

#changing the data type to short names
july_oct_hmis <- july_oct_hmis |>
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
unique(july_oct_hmis$data_type) #corrected

#-----------------------------------------------------------------------------------------
#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(july_oct_hmis$period)

eth_months <- c("Meskerem", "Tikemet","Hidar","Tahsas",
                "Tir","Yekatit","Megabit","Miyaziya",
                "Ginbot","Sene","Hamle","Nehase")

# Step 2: extract month and year
july_oct_hmis <- july_oct_hmis %>%
  mutate(
    eth_month = word(period, 1),          # safer extraction
    eth_year  = as.integer(word(period, 2)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    eth_day   = 1 # if you want the first day of the month
  )

#step 3 creating the respective greg months
greg_months <- c(1,2,3,4,5,6,7,8,9,10,11,12) # approx Gregorian months

# step 4- eth to greg Conversion helper
eth_to_greg <- function(eth_year, eth_month_num, eth_day = 1) {
  greg_year <- ifelse(eth_month_num >= 1 & eth_month_num <= 4,
                      eth_year + 7,   # Meskerem–Tahsas → EC + 7
                      eth_year + 8)   # Tir–Pagume → EC + 8
  
  greg_months <- c(10,11,12,1,2,3,4,5,6,7,8,9)
  greg_month  <- greg_months[eth_month_num]
  
  as.Date(sprintf("%04d-%02d-%02d", greg_year, greg_month, eth_day))
}

# Apply the conversion to july_oct_hmis
july_oct_hmis <- july_oct_hmis %>%
  mutate(
    eth_month = word(period, 1),
    eth_year  = as.integer(word(period, -1)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))

#----------------------------------------------------------------------------------------
#georgaphic cleaning
unique(july_oct_hmis$org_unit)

#creating vector for region
region <- c("Gambella Region", "Sidama Region","Oromia Region",
            "Afar Region", "South Ethiopia Region", "Tigray Region",
            "Somali Region","Central Ethiopian region", "Amhara Region",
            "South West Ethiopia Region", "Harari Region", 
            "Benishangul Gumuz Regional Health Bureau", 
            "Addis Ababa City Administration", "Dire Dawa City Administration")

#rename org unit name to region and cleaning regional names
july_oct_hmis_clean <- july_oct_hmis |>
  filter(org_unit %in% region) |>
  rename(region= org_unit) |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

unique(july_oct_hmis_clean$region)

#lets check if there are regions in the hmis that are not in the geo lookup
data.frame(region= unique(july_oct_hmis_clean$region)) |>
  filter(!region %in% unique(geo_lookup$region)) #0

#keeping only the cols i want
july_oct_hmis_clean <- july_oct_hmis_clean |>
  mutate(year= year(greg_date))|>
  select(region, eth_month,eth_year, 
         greg_date,year, data_type,age_range,sex, out_come,dept, value)

#integrating pop data______________________________________________________________
# lets project population number for the years 2017-2025 based on 
# 2022 pop number in the sf
geo_lookup_long <- geo_lookup |>
  mutate(pop_2021= round(pop_2022*(1.0266^-1),0),
         pop_2020= round(pop_2021*(1.0266^-1),0),
         pop_2019= round(pop_2020*(1.0266^-1),0),
         pop_2018= round(pop_2019*(1.0266^-1),0),
         pop_2017= round(pop_2018*(1.0266^-1),0),
         pop_2023= round(pop_2022*(1.0266^1),0),
         pop_2024= round(pop_2023*(1.0266^1),0),
         pop_2025= round(pop_2024*(1.0266^1),0))|>
  pivot_longer(cols= starts_with("pop"), 
               names_to = "year", 
               values_to = "population") |>
  mutate(year = as.numeric(gsub("pop_", "", year))) |>
  filter(year %in% c(2024:2025))

#aggregating the population at region level
geo_lookup_long <- geo_lookup_long |>
  group_by(region, year) |>
  summarise(population= sum(population, na.rm = T), .groups = "drop")

#lets left join the long shape file with the hmis
hmis_pop_data_integrated <- july_oct_hmis_clean |>
  left_join(geo_lookup_long, by= c("region", "year"))


#saving the cleaned Tikimt hmis
write_csv(hmis_pop_data_integrated, "data/processed/for_dashboard/july_oct_hmis_cleaned-with-pop.csv")
