rm(list = ls())

#libraries
library(tidyverse)
library(janitor)

#reading the required data
hmis_mortality_2014_2018 <- read_csv("data/for mtr/monthly 2014-1017/mortality data 2014-2018.csv")

# 2. Shape file
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#standardizing the hmis
hmis_mortality_2014_2018 <- hmis_mortality_2014_2018 |>
  janitor::clean_names() |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

# checking if there are unmatched regional names
data.frame(regions= unique(hmis_mortality_2014_2018$region)) |>
  filter(!regions %in% unique(geo_lookup$region)) # 0

#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(hmis_mortality_2014_2018$period)

eth_months <- c("Meskerem", "Tikemet","Hidar","Tahesas",
                "Tir","Yekatit","Megabit","Miazia",
                "Ginbot","Sene","Hamle","Nehase")

# Step 2: extract month and year
hmis_mortality_2014_2018 <- hmis_mortality_2014_2018 %>%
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

# Apply the conversion to hmis_mortality_2014_2018
hmis_mortality_2014_2018 <- hmis_mortality_2014_2018 %>%
  mutate(
    eth_month = word(period, 1),
    eth_year  = as.integer(word(period, -1)),
    #eth_month = str_extract(period, "[A-Za-z]+"),
    #eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))


hmis_mortality_2014_2018 |>
  filter(is.na(greg_date)) # checking if there are NA greg date values, 0

# checking the unique greg_years
unique(hmis_mortality_2014_2018$greg_date) #60 months

# keeping only the cols i want
hmis_mortality_2014_2018 <- hmis_mortality_2014_2018 |>
  mutate(greg_month= month(greg_date, label = T),
         greg_year = year(greg_date)) |>
  select(region,greg_date, mortality)

#checking the total malaria related deaths
hmis_mortality_2014_2018 |>
  summarise(total_death= sum(mortality, na.rm = T)) #2246

# checking the unique greg_years
unique(hmis_mortality_2014_2018$greg_date)

# saving the cleaned mortality data
write_csv(hmis_mortality_2014_2018, "data/processed/for mtr/montly_2014_2018_mortality_data_cleaned.csv")
