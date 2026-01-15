rm(list = ls())

# libraries
library(tidyverse)
library(janitor)
library(lubridate)

# reading the Jan - Nov 2025 Hmis
# 1. all data elements without outcome
monthly_2014_2018 <- read_csv("data/for mtr/monthly 2014-1017/2014-2018 hmis.csv") 

# 2. Shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

# converting to longer form
# 1. all data elements
monthly_2014_2018_long  <-monthly_2014_2018 |>
  pivot_longer(cols = contains(c("B50", "ESV", "RDT")),
               names_to = "data_type",
               values_to = "value")


#standardizing the hmis
monthly_2014_2018_long <- monthly_2014_2018_long |>
  janitor::clean_names() |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

#looking at the variables
names(monthly_2014_2018_long)


# cleaning the data type to a shorter name
# 1. checking the data_types in the HMIS
unique(monthly_2014_2018_long$data_type)

#changing the data type to short names
monthly_2014_2018_long <- monthly_2014_2018_long |>
  mutate(
    data_type = case_when(
      data_type %in% c(
        "ESV-ICD11 1F40 - Malaria due to Plasmodium falciparum",
        "ESV-ICD11 1F44 - Other parasitologically confirmed malaria",
        "B50-196 Malaria (Plasmodium falciparum malaria)",
        "B50-197 Malaria (Plasmodium falciparum malaria with cerebral complications)",
        "B50-198 Malaria (Other severe and complicated Plasmodium falciparum malaria)",
        "B50-199 Malaria (Plasmodium falciparum malaria unspecified)",
        "B50-204 Malaria (Unspecified malaria)"
      ) ~ "pf_conf",
      
      data_type %in% c(
        "ESV-ICD11 1F41 - Malaria due to Plasmodium vivax",
        "B50-200 Malaria (Plasmodium vivax malaria)",
        "B50-201 Malaria (Plasmodium vivax malaria with other complications)",
        "B50-202 Malaria (Plasmodium vivax malaria without complication)"
      ) ~ "pv_conf",
      
      data_type == "MAL_Slides or RDT Positive" ~ "positives",
      
      data_type == "ESV-ICD11 1F45 - Malaria without parasitological confirmation" ~ "presumed",
      
      data_type %in% c(
        "MAL_Slides or RDT performed for malaria diagnosis",
        "-2017_Total number of slides or RDT performed for malaria diagnosis"
      ) ~ "tested",
      
      data_type == "ESV-ICD11 1F42 - Malaria due to Plasmodium malariae" ~ "pm_conf",
      
      data_type == "ESV-ICD11 1F43 - Malaria due to Plasmodium ovale" ~ "po_conf",
      
      data_type %in% c(
        "ESV-ICD11 1F40/1F41 -  Malaria due to Plasmodium falciparum associated with Malaria due to Plasmodium Vivax (Mixed Malaria)",
        "B50-203 Mixed Malaria (Other parasitologically confirmed malaria)"
      ) ~ "mixed_conf",
      
      TRUE ~ data_type
    )
  )


#rechecking the data types
unique(monthly_2014_2018_long$data_type) #corrected

#checking the periods for the hmis
unique(monthly_2014_2018_long$period) 

#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(monthly_2014_2018_long$period)

eth_months <- c("Meskerem", "Tikemet","Hidar","Tahesas",
                "Tir","Yekatit","Megabit","Miazia",
                "Ginbot","Sene","Hamle","Nehase")

# Step 2: extract month and year
monthly_2014_2018_long <- monthly_2014_2018_long %>%
  mutate(
    eth_month = str_extract(period, "[A-Za-z]+"),
    eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    eth_day   = 1 # the first day of the month
  )

#step 3 creating the respective greg months
greg_months <- c(9, 10, 11, 12,1,2,3,4,5,6,7,8) # approx Gregorian months

# step 4- eth to greg Conversion helper
eth_to_greg <- function(eth_year, eth_month_num, eth_day = 1) {
  greg_year <- ifelse(eth_month_num >= 1 & eth_month_num <= 4,
                      eth_year + 7,   # Meskerem–Tahsas → EC + 7
                      eth_year + 8)   # Tir–Pagume → EC + 8
  
  greg_months <- c(9,10,11,12,1,2,3,4,5,6,7,8,9)
  greg_month  <- greg_months[eth_month_num]
  
  as.Date(sprintf("%04d-%02d-%02d", greg_year, greg_month, eth_day))
}

# Apply the conversion to monthly_2014_2018_long
monthly_2014_2018_long <- monthly_2014_2018_long %>%
  mutate(
    eth_month = word(period, 1),
    eth_year  = as.integer(word(period, -1)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))


monthly_2014_2018_long |>
  filter(is.na(greg_date)) # checking if there are NA greg date values

# checking the unique greg_years
unique(monthly_2014_2018_long$greg_date) #48 months

# keeping only the cols i want
monthly_2014_2018_long <- monthly_2014_2018_long |>
  mutate(greg_month= month(greg_date, label = T),
         greg_year = year(greg_date)) |>
  select(region,eth_month, eth_year,
         greg_date, greg_month, greg_year, data_type, value)

#georgaphic cleaning- regional
unique(monthly_2014_2018_long$region)

# checking if there are unmatched regional names
data.frame(regions= unique(monthly_2014_2018_long$region)) |>
  filter(!regions %in% unique(geo_lookup$region)) # 0

# saving the hmis for geographic cleaning
write_csv(monthly_2014_2018_long, "data/processed/for mtr/hmis_2014_2018_monthly_cleaned.csv")

#----------------------------------------------------------------------------------------