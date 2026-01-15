rm(list = ls())

# libraries
library(tidyverse)

# reading the required data
hmis_2014_2017 <- read_csv("data/processed/for mtr/monthly_hmis_2014_2017_pop_integrated.csv")

# 2. mortality data
mortality_2014_2017 <- read_csv("data/processed/for mtr/montly_2014_2017_mortality_data_cleaned.csv")

# joining the 2 datasets
hmis_2014_2017_fin <- hmis_2014_2017 |>
  left_join(mortality_2014_2017, by= c("region", "greg_date"))

# changing the data_type and mortality to wide form so that we can 
# put mortality as one data type
hmis_2014_2017_fin <- hmis_2014_2017_fin |>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  pivot_longer(cols = c("mixed_conf","pf_conf", "pm_conf",
                        "po_conf", "positives", "tested", "pv_conf",
                        "presumed", "mortality"),
               names_to = "data_type",
               values_to = "value")

# checking the total deaths
hmis_2014_2017_fin |>
  filter(data_type == "mortality") |>
  summarise(total_death = sum(value, na.rm = T)) #1863, correct

#making the hmis data aligned with the NSP period writting style
hmis_2014_2017_fin <- hmis_2014_2017_fin %>%
  mutate(
    nsp_start_year = if_else(
      greg_month >= 7,
      greg_year,
      greg_year - 1
    ),
    
    nsp_year = paste0(
      nsp_start_year, "/",
      substr(nsp_start_year + 1, 3, 4)
    )
  ) |>
  select(-nsp_start_year)


# saving the joined final hmis
write_csv(hmis_2014_2017_fin, "data/processed/for mtr/2014_2017_monthly_hmis_fin_for_analysis.csv")
  