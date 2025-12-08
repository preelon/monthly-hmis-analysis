# This script is prepared to ananlyze the SW region malaria trend

rm(list=ls())

options(scipen = 999)

#libraries
library(tidyverse)
library(lubridate)


# loading the data
# 1. all data element
sw_hmis_5yrs <- read_csv("data/raw/Sout_west/SW all data elements (2021-2025).csv") |>
  janitor::clean_names()

#checking the periods for the hmis
unique(sw_hmis_5yrs$period) 

#geo look up for geographic cleaning
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#looking at the variables
names(sw_hmis_5yrs)

#looking at the data and renaming it to data_type
unique(sw_hmis_5yrs$data)

# renaming the columns in a clear way
sw_hmis_5yrs  <- sw_hmis_5yrs |>
  rename(data_type = data)


names(sw_hmis_5yrs)

#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(sw_hmis_5yrs$data_type)

#changing the data type to short names
sw_hmis_5yrs <- sw_hmis_5yrs |>
  mutate(data_type = case_when(data_type %in% c("ESV-ICD11 1F40 - Malaria due to Plasmodium falciparum",
                                                "ESV-ICD11 1F44 - Other parasitologically confirmed malaria",
                                                "B50-197 Malaria (Plasmodium falciparum malaria with cerebral complications)",
                                                "B50-204 Malaria (Unspecified malaria)",
                                                "B50-198 Malaria (Other severe and complicated Plasmodium falciparum malaria)",
                                                "B50-199 Malaria (Plasmodium falciparum malaria unspecified)",
                                                "B50-196 Malaria (Plasmodium falciparum malaria)") ~ "pf_conf",
                               data_type %in% c("ESV-ICD11 1F41 - Malaria due to Plasmodium vivax",
                                                "B50-202 Malaria (Plasmodium vivax malaria without complication)",
                                                "B50-200 Malaria (Plasmodium vivax malaria)",
                                                "B50-201 Malaria (Plasmodium vivax malaria with other complications)")~ "pv_conf",
                               data_type== "MAL_Slides or RDT Positive" ~ "positives",
                               data_type== "ESV-ICD11 1F45 - Malaria without parasitological confirmation" ~ "presumed",
                               data_type== "MAL_Slides or RDT performed for malaria diagnosis" ~ "tested",
                               data_type %in% c("ESV-ICD11 1F42 - Malaria due to Plasmodium malariae") ~ "pm_conf",
                               data_type== "ESV-ICD11 1F43 - Malaria due to Plasmodium ovale" ~ "po_conf",
                               data_type %in% c("ESV-ICD11 1F40/1F41 -  Malaria due to Plasmodium falciparum associated with Malaria due to Plasmodium Vivax (Mixed Malaria)",
                                                "B50-203 Mixed Malaria (Other parasitologically confirmed malaria)") ~ "mixed_conf",
                               TRUE ~ data_type))

#rechecking the data types
unique(sw_hmis_5yrs$data_type) #corrected

#integrating pop data______________________________________________________________
# lets project population number for the years 2017-2025 based on 
# 2022 pop number in the sf
geo_lookup_long <- geo_lookup |>
  filter(region == "South West") |>
  mutate(pop_2021= round(pop_2022*(1.0266^-1),0),
         pop_2020= round(pop_2021*(1.0266^-1),0),
         pop_2019= round(pop_2020*(1.0266^-1),0),
         pop_2018= round(pop_2019*(1.0266^-1),0),
         pop_2017= round(pop_2018*(1.0266^-1),0),
         pop_2023= round(pop_2022*(1.0266^1),0),
         pop_2024= round(pop_2023*(1.0266^1),0),
         pop_2025= round(pop_2024*(1.0266^1),0),
         pop_2026 =round(pop_2025*(1.0266^1),0))|>
  pivot_longer(cols= starts_with("pop"), 
               names_to = "year", 
               values_to = "population") |>
  mutate(year = as.numeric(gsub("pop_", "", year)))

# changing the period in the hmis to gregorean calendar
sw_hmis_5yrs$greg_year <- sw_hmis_5yrs$period + 7

#aggregating the population at region level
geo_lookup_long <- geo_lookup_long |>
  group_by(year) |>
  summarise(population= sum(population, na.rm = T), .groups = "drop") 

#lets left join the long shape file with the hmis
sw_hmis_5yrs_popintegrated <- sw_hmis_5yrs |>
  left_join(geo_lookup_long, by= c("greg_year"= "year"))


# trend of confirmed malaria cases
sw_hmis_5yrs_popintegrated |>
  filter(data_type %in% c("positives", "tested")) |>
  group_by(greg_year, data_type) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = greg_year, y = value, color = data_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_text(aes(label = value), vjust = -0.9, size = 4) +  # <-- add this line
  scale_x_continuous(breaks = unique(sw_hmis_5yrs_popintegrated$greg_year)) +
  labs(
    title = "Total test and Confirmed malaria case trend",
    subtitle = "SWR (2020 - 2025)",
    x = "Year",
    y = "Count"
  ) +
  theme_minimal()

ggsave("data/SWR_test-and positive-trend.png", width = 8, height = 6)

# trend of confirmed malaria cases in Eth Calendar
sw_hmis_5yrs_popintegrated |>
  filter(data_type %in% c("positives", "tested")) |>
         #period != 2018) |>
  mutate(period = factor(period, levels = c("2013", "2014", "2015",
                                            "2016","2017", "2018"))) |>
  group_by(period, data_type) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = period, y = value, color = data_type, group = data_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_text(aes(label = value), vjust = -0.9, size = 4) +
  scale_x_discrete() +   # FIXED
  labs(
    title = "Total Test and Confirmed Malaria Case Trend (2013 - 2018 Eth Calendar)",
    subtitle = "Note: the 2018 data is upto Hidar 2018",
    x = "Year",
    y = "Count"
  ) +
  theme_minimal()


ggsave("data/SWR_test-and positive-trend-ETH-calendar.png", width = 8, height = 6)

# incidence
sw_hmis_5yrs_popintegrated |>
  filter(data_type == "positives") |>
  group_by(greg_year, population) |>
  summarise(total = sum(value, na.rm = TRUE)) |>
  mutate(api = (total / population) * 1000,
         api_label = round(api, 1)) |>     # <-- add this
  select(greg_year, api, api_label) |>
  ggplot(aes(x = greg_year, y = api)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  geom_text(aes(label = api_label),        # <-- use api_label
            vjust = -0.9,
            size = 3,
            fontface = "bold") +
  labs(
    title = "Annual Parasitic incidence trend (2020 - 2025)",
    y = "Incidence per 1000",
    x = "Year"
  ) +
  theme_minimal()


ggsave("data/SWR_incidence-trend.png", width = 8, height = 6)


# incidence in Eth calendar
sw_hmis_5yrs_popintegrated |>
  filter(data_type %in% c("positives"),
         period != 2018) |>
  mutate(period = factor(period, levels = c("2013", "2014", "2015",
                                            "2016","2017"))) |>
  group_by(period) |>
  summarise(total = sum(value, na.rm = TRUE),
            population = first(population)) |>
  mutate(api = (total / population) * 1000,
         api_label = round(api, 1)) |>     # <-- add this
  select(period, api, api_label) |>
  ggplot(aes(x = period, y = api, group = 1)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  geom_text(aes(label = api_label),        # <-- use api_label
            vjust = -0.9,
            size = 3,
            fontface = "bold") +
  labs(
    title = "Annual Parasitic incidence trend",
    subtitle = "2013 - 2017 Eth Calendar",
    y = "Incidence per 1000",
    x = "Year"
  ) +
  theme_minimal()


ggsave("data/SWR_incidence-trend-Eth-trend.png", width = 8, height = 6)

# reading mortality data
sw_mortality_5yrs <- read_csv("data/raw/Sout_west/SW death included (2021-2025).csv")|>
  janitor::clean_names() |>
  rename(data_type = data)


# #changing the data type to short names
sw_mortality_5yrs <- sw_mortality_5yrs |>
  mutate(data_type = case_when(data_type %in% c("ESV-ICD11 1F40 - Malaria due to Plasmodium falciparum",
                                                "ESV-ICD11 1F44 - Other parasitologically confirmed malaria",
                                                "B50-197 Malaria (Plasmodium falciparum malaria with cerebral complications)",
                                                "B50-204 Malaria (Unspecified malaria)",
                                                "B50-198 Malaria (Other severe and complicated Plasmodium falciparum malaria)",
                                                "B50-199 Malaria (Plasmodium falciparum malaria unspecified)",
                                                "B50-196 Malaria (Plasmodium falciparum malaria)") ~ "pf_conf",
                               data_type %in% c("ESV-ICD11 1F41 - Malaria due to Plasmodium vivax",
                                                "B50-202 Malaria (Plasmodium vivax malaria without complication)",
                                                "B50-200 Malaria (Plasmodium vivax malaria)",
                                                "B50-201 Malaria (Plasmodium vivax malaria with other complications)")~ "pv_conf",
                               data_type== "MAL_Slides or RDT Positive" ~ "positives",
                               data_type== "ESV-ICD11 1F45 - Malaria without parasitological confirmation" ~ "presumed",
                               data_type== "MAL_Slides or RDT performed for malaria diagnosis" ~ "tested",
                               data_type %in% c("ESV-ICD11 1F42 - Malaria due to Plasmodium malariae") ~ "pm_conf",
                               data_type== "ESV-ICD11 1F43 - Malaria due to Plasmodium ovale" ~ "po_conf",
                               data_type %in% c("ESV-ICD11 1F40/1F41 -  Malaria due to Plasmodium falciparum associated with Malaria due to Plasmodium Vivax (Mixed Malaria)",
                                                "B50-203 Mixed Malaria (Other parasitologically confirmed malaria)") ~ "mixed_conf",
                               TRUE ~ data_type))


#checking the datatypes after correction
unique(sw_mortality_5yrs$data_type)

# changing the period in the hmis to gregorean calendar
sw_mortality_5yrs$greg_year <- sw_mortality_5yrs$period + 7

#lets left join the long shape file with the mortality data
sw_hmis_5yrs_mortality_pop <- sw_mortality_5yrs |>
  left_join(geo_lookup_long, by= c("greg_year"= "year"))


# total malaria death rate per 100000
sw_hmis_5yrs_mortality_pop |>
  filter(
    data_type != "presumed",
    departments_opd_ipd_categories == "IPD",
    outcome_morbidity_mortality == "Mortality"
  ) |>
  group_by(greg_year) |>
  summarise(
    total_death = sum(value, na.rm = TRUE),
    population = first(population),    # assumes population is annual
    .groups = "drop"
  ) |>
  mutate(death_rate = round((total_death / population) * 100000, 2)) |>
  ggplot(aes(x = greg_year, y = death_rate)) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 2) +
  geom_text(aes(label = death_rate), vjust = -0.9, size = 4, fontface = "bold") +
  labs(
    title = "Malaria-related death per 100,000 population trend",
    subtitle = "2020 - 2024",
    x = "Year",
    y = "Death rate (per 100,000)"
  ) +
  theme_minimal()


ggsave("data/SWR_death-rate-trend.png", width = 8, height = 6)  



# total malaria death rate per 100000 (ETH calendar)
sw_hmis_5yrs_mortality_pop |>
  filter(
    data_type != "presumed",
    departments_opd_ipd_categories == "IPD",
    outcome_morbidity_mortality == "Mortality",
    period != 2018
  ) |>
  group_by(period) |>
  summarise(
    total_death = sum(value, na.rm = TRUE),
    population = first(population),    # assumes population is annual
    .groups = "drop"
  ) |>
  mutate(death_rate = round((total_death / population) * 100000, 2)) |>
  ggplot(aes(x = period, y = death_rate)) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 2) +
  geom_text(aes(label = death_rate), vjust = -0.9, size = 4, fontface = "bold") +
  labs(
    title = "Malaria-related death per 100,000 population trend",
    subtitle = "2013 - 2017 Eth Calendar",
    x = "Year",
    y = "Death rate (per 100,000)"
  ) +
  theme_minimal()


ggsave("data/SWR_death-rate-trend-ETH-Calendar.png", width = 8, height = 6)  

#absoulue death count trend
sw_mortality_5yrs |>
  filter(data_type != "presumed",
         departments_opd_ipd_categories == "IPD",
         outcome_morbidity_mortality == "Mortality") |>
  group_by(greg_year) |>
  summarise(total_death = sum(value, na.rm = T), .groups = "drop") |>
  ggplot(aes(x = greg_year, y= total_death)) +
  geom_line(linewidth= 1.5) +
  geom_point(size = 2) +
  geom_text(aes(label = total_death), vjust = -1, size = 4, fontface = "bold")+
  labs(title = "Number of deaths trend",
       subtitle = "SWR (2020-2025)",
       x= "Year",
       y= "Count") +
  theme_minimal()

ggsave("data/SWR_death-count-trend.png", width = 8, height = 6) 


#absoulue death count trend (ETH Calendar)
sw_mortality_5yrs |>
  filter(data_type != "presumed",
         departments_opd_ipd_categories == "IPD",
         outcome_morbidity_mortality == "Mortality") |>
  group_by(period) |>
  summarise(total_death = sum(value, na.rm = T), .groups = "drop") |>
  ggplot(aes(x = period, y= total_death)) +
  geom_line(linewidth= 1.5) +
  geom_point(size = 2) +
  geom_text(aes(label = total_death), vjust = 2.4, size = 4,color= "blue",  fontface = "bold")+
  labs(title = "Number of deaths trend (2013-2017 Eth calendar)",
       subtitle = "Note: the 2018 data is upto Hidar 2018",
       x= "Year",
       y= "Count") +
  theme_minimal()

ggsave("data/SWR_death-count-trend-Eth-Trend.png", width = 8, height = 6)
