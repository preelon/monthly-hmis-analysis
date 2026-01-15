rm(list = ls())

# libraries
library(tidyverse)

# reading the required data
hmis_2014_2018 <- read_csv("data/processed/for mtr/monthly_hmis_2014_2018_pop_integrated.csv") |>
  filter(
    !(eth_year == 2018 & eth_month %in% c(
      "Tir", "Yekatit", "Megabit", "Miazia",
      "Ginbot", "Sene", "Hamle", "Nehase", "Hamle", "Nehase"
    ))
  )

# 2. mortality data
mortality_2014_2018 <- read_csv("data/processed/for mtr/montly_2014_2018_mortality_data_cleaned.csv")

# joining the 2 datasets
hmis_2014_2018_fin <- hmis_2014_2018 |>
  left_join(mortality_2014_2018, by= c("region", "greg_date"))

# changing the data_type and mortality to wide form so that we can 
# put mortality as one data type
hmis_2014_2018_fin <- hmis_2014_2018_fin |>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  pivot_longer(cols = c("mixed_conf","pf_conf", "pm_conf",
                        "po_conf", "positives", "tested", "pv_conf",
                        "presumed", "mortality"),
               names_to = "data_type",
               values_to = "value") 

# checking the total deaths
hmis_2014_2018_fin |>
  filter(data_type == "mortality") |>
  summarise(total_death = sum(value, na.rm = T)) #2246, correct

# creating eth_month num
hmis_2014_2018_fin <- hmis_2014_2018_fin %>%
  mutate(
    eth_month_num = case_when(
      eth_month == "Meskerem" ~ 1,
      eth_month == "Tikemet" ~ 2,
      eth_month == "Hidar"    ~ 3,
      eth_month == "Tahesas"  ~ 4,
      eth_month == "Tir"      ~ 5,
      eth_month == "Yekatit"  ~ 6,
      eth_month == "Megabit"  ~ 7,
      eth_month == "Miazia"   ~ 8,
      eth_month == "Ginbot"   ~ 9,
      eth_month == "Sene"     ~ 10,
      eth_month == "Hamle"    ~ 11,
      eth_month == "Nehase"   ~ 12,
      TRUE ~ NA_real_
    )
  )

# check if there are NAs under eth_month_num col
hmis_2014_2018_fin |>
  filter(is.na(eth_month_num)) # no NA

# creating efy vectors
efy_2014 <- list(
  year  = c(2013, 2014),
  month = list(11:12, 1:10)
)

efy_2015 <- list(
  year  = c(2014, 2015),
  month = list(11:13, 1:10)
)

efy_2016 <- list(
  year  = c(2015, 2016),
  month = list(11:13, 1:10)
)

efy_2017 <- list(
  year  = c(2016, 2017),
  month = list(11:13, 1:10)
)

efy_2018 <- list(
  year  = c(2017, 2018),
  month = list(11:13, 1:10)
)


#creating eth_fiscal year
hmis_2014_2018_fin <- hmis_2014_2018_fin %>%
  mutate(
    eth_fiscal_year = case_when(
      
      (eth_year == 2013 & eth_month_num %in% 11:13) |
        (eth_year == 2014 & eth_month_num %in% 1:10) ~ 2014,
      
      (eth_year == 2014 & eth_month_num %in% 11:13) |
        (eth_year == 2015 & eth_month_num %in% 1:10) ~ 2015,
      
      (eth_year == 2015 & eth_month_num %in% 11:13) |
        (eth_year == 2016 & eth_month_num %in% 1:10) ~ 2016,
      
      (eth_year == 2016 & eth_month_num %in% 11:13) |
        (eth_year == 2017 & eth_month_num %in% 1:10) ~ 2017,
      
      (eth_year == 2017 & eth_month_num %in% 11:13) |
        (eth_year == 2018 & eth_month_num %in% 1:10) ~ 2018,
      
      TRUE ~ NA_real_
    )
  )

# checking if there are NA under eth fy
hmis_2014_2018_fin |>
  filter(is.na(eth_fiscal_year)) #0

# saving the joined final hmis
write_csv(hmis_2014_2018_fin, "data/processed/for mtr/2014_2018_monthly_hmis_fin_for_analysis.csv")
