# this script aims to perform common variable standardization
# 1. standadizing varizble names
# 2. standardizing data element names
# 3. standardizing age range
# 4. cahnging Eth calendar to greg calendar

rm(list = ls())

#libraries
library(tidyverse)
library(lubridate)
library(janitor) 


#reading the required data
#1. hmis
jan_nov_hmis <- read_csv("data/raw/for gudissa's request/jan_nov_2025_hmis/hmis-jan-nov-2025.csv") |>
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
unique(jan_nov_hmis$period)  # Tir 2017 to Hidar 2018

#looking at the variables
names(jan_nov_hmis)

#looking at the age_group
unique(jan_nov_hmis$age_group) # 5-14 and 1-4 ranges are set as month day

# correcting the age range obs as some of the ranges interpreted as dates
jan_nov_hmis <- jan_nov_hmis |>
  mutate(age_group = case_when(age_group == "4-Jan" ~ "1 - 4",
                               age_group == "14-May" ~ "5 - 14",
                               T ~ age_group))

# checking the unique values for outcome and department
table(jan_nov_hmis$outcome,useNA = "ifany")

table(jan_nov_hmis$department,useNA = "ifany")

#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(jan_nov_hmis$data_type)

#changing the data type to short names
jan_nov_hmis <- jan_nov_hmis |>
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
unique(jan_nov_hmis$data_type) #corrected

#-----------------------------------------------------------------------------------------
#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(jan_nov_hmis$period)

eth_months <- c("Meskerem", "Tikemet","Hidar","Tahsas",
                "Tir","Yekatit","Megabit","Miazia",
                "Ginbot","Sene","Hamle","Nehase")

# Step 2: extract month and year
jan_nov_hmis <- jan_nov_hmis %>%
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

# Apply the conversion to jan_nov_hmis
jan_nov_hmis <- jan_nov_hmis %>%
  mutate(
    eth_month = word(period, 1),
    eth_year  = as.integer(word(period, -1)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))

# keeping only the cols i want
jan_nov_hmis <- jan_nov_hmis |>
  mutate(greg_month= month(greg_date, label = T),
         greg_year = year(greg_date)) |>
  select(region, age_group, sex, eth_month, eth_year,
         greg_date, greg_month, greg_year,  department, outcome, data_type, value)

# checking the unique greg_years
unique(jan_nov_hmis$greg_year)

# saving the hmis for geographic cleaning
write_csv(jan_nov_hmis, "data/processed/for gudissa's request/jan-nov-2025 hmis/2. jan_nov_hmis_general_cleaning_completed.csv")

#----------------------------------------------------------------------------------------
