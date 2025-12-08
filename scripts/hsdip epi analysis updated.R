# This script is prepared to bind the service and disease data

rm(list=ls())

options(scipen = 999)

#libraries
library(tidyverse)
library(lubridate)


# loading the data
# 1. all data element
hmis_5yrs <- read_csv("data/raw/hsdip_epi/hmis_5yrs_updated.csv") |>
  select(-Numerator, -Denominator, -Factor, -Multiplier,-Divisor)|>
  janitor::clean_names()

#checking the periods for the hmis
unique(hmis_5yrs$period) 

#geo look up for geographic cleaning
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#looking at the variables
names(hmis_5yrs)

#looking at the data and renaming it to data_type
unique(hmis_5yrs$data)

# renaming the columns in a clear way
hmis_5yrs  <- hmis_5yrs |>
  rename(data_type = data)


names(hmis_5yrs)

#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(hmis_5yrs$data_type)

#changing the data type to short names
hmis_5yrs <- hmis_5yrs |>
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
unique(hmis_5yrs$data_type) #corrected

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
  mutate(year = as.numeric(gsub("pop_", "", year))) 

# Changing meskerem, tikimt and hidar 2018 to just 2018
hmis_5yrs <- hmis_5yrs |>
  mutate(period = case_when(
    as.character(.data$period) %in% c("Meskerem 2018", "Tikemet 2018", "Hidar 2018") ~ "2018",
    TRUE ~ as.character(.data$period)
  ))

# changing the period in the hmis to gregorean calendar
hmis_5yrs$greg_year <- as.numeric(hmis_5yrs$period) + 7

#aggregating the population at region level
geo_lookup_long <- geo_lookup_long |>
  group_by(year) |>
  summarise(population= sum(population, na.rm = T), .groups = "drop")

#lets left join the long shape file with the hmis
hmis_5yrs_popintegrated <- hmis_5yrs |>
  left_join(geo_lookup_long, by= c("greg_year"= "year"))


# trend of confirmed malaria cases

hmis_5yrs_popintegrated |>
  filter(data_type %in% c("positives", "tested"),
         greg_year >= 2022) |>
  group_by(greg_year, data_type) |>
  summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
  ggplot(aes(x = greg_year, y = value, color = data_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_text(aes(label = value), vjust = -1, size = 3) +  # <-- add this line
  labs(
    title = "Total test and Confirmed malaria case trend",
    subtitle = "2022 - 2025",
    x = "Year",
    y = "Count"
  ) +
  theme_minimal()

ggsave("data/test-and positive-trend-updated.png", width = 10, height = 8)

# incidence
hmis_5yrs_popintegrated |>
  filter(data_type == "positives",
         greg_year >= 2022) |>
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
            vjust = -0.5,
            size = 5,
            fontface = "bold") +
  labs(
    title = "Annual Parasitic incidence trend (2022 - 2025)",
    y = "Incidence per 1000",
    x = "Year"
  ) +
  theme_minimal()


ggsave("data/incidence-trend-updated.png", width = 8, height = 6)



# reading mortality data
mortality_5yrs <- read_csv("data/raw/hsdip_epi/hmis_5yrs_mortality_updated.csv")|>
  janitor::clean_names() |>
  rename(data_type = data)|>
  select(data_type, period, value)

# Changing meskerem, tikimt and hidar 2018 to just 2018
mortality_5yrs <- mortality_5yrs |>
  mutate(period = case_when(
    as.character(.data$period) %in% c("Meskerem 2018", "Tikemet 2018", "Hidar 2018") ~ "2018",
    TRUE ~ as.character(.data$period)
  ))

# changing the period in the hmis to gregorean calendar
mortality_5yrs$greg_year <- as.numeric(mortality_5yrs$period) + 7


#changing the data type to short names
mortality_5yrs <- mortality_5yrs |>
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


#lets left join the long shape file with the mortality data
hmis_5yrs_mortality_pop <- mortality_5yrs |>
  left_join(geo_lookup_long, by= c("greg_year"= "year"))


# total malaria death rate per 100000
hmis_5yrs_mortality_pop |>
  filter(!data_type =="presumed",
         greg_year >= 2022)|>
  group_by(greg_year, population)|>
  summarise(total_death = sum(value, na.rm = T))|>
  mutate(death_rate = round((total_death/population) * 100000,2))|>
  select(greg_year, death_rate)|>
  ggplot(aes(x= greg_year, y= death_rate))+
  geom_line(linewidth=1.5)+
  geom_point(size = 2)+
  geom_text(aes(label = death_rate), vjust = 2, size = 4, fontface = "bold") + 
  labs(title = "Malaria-related death trend",
       subtitle = "2022 - 2025",
       x= "Year",
       y= "Death rate (per 100000)")+
  theme_minimal()

ggsave("data/death-rate-trend_updated.png", width = 8, height = 6)  

