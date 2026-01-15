rm(list = ls())

#libraries
library(tidyverse)
library(lubridate)

#reading the required data
#hmis
mortality_q1_24_25 <- read_csv("data/raw/mortality for q1 2017&2018.csv")|>
  janitor::clean_names() |>
  rename(data_type = data)|>
  select(-numerator, -factor, -divisor, -multiplier,-denominator)

#checking if the hmis is only for the Tikimt month
unique(mortality_q1_24_25$period) 

#geo look up for geograhic cleaning
geo_lookup <- read_csv("data/processed/eth_shape_file_updated.csv")

#looking at the variables
names(mortality_q1_24_25)

#looking at the data and renaming it to data_type
unique(mortality_q1_24_25$data_type)


names(mortality_q1_24_25)

#--------------------------------------------------------------------------------------------
# checking the data_types in the HMIS
unique(mortality_q1_24_25$data_type)

#changing the data type to short names
mortality_q1_24_25 <- mortality_q1_24_25 |>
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
unique(mortality_q1_24_25$data_type) #corrected

#-----------------------------------------------------------------------------------------
#lets change the period YMD form
#1st-lets create a month look up
# Month lookup (Ethiopian → month number)
unique(mortality_q1_24_25$period)

eth_months <- c("Tikemet","Hidar","Tahsas",
                "Tir","Yekatit","Megabit","Miyaziya",
                "Ginbot","Sene","Hamle","Nehase", "Meskerem")

# Step 2: extract month and year
mortality_q1_24_25 <- mortality_q1_24_25 %>%
  mutate(
    eth_month = str_extract(period, "[A-Za-z]+"),
    eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    eth_day   = 1 # if you want the first day of the month
  )

#step 3 creating the respective greg months
greg_months <- c(10,11,12,1,2,3,4,5,6,7,8,9) # approx Gregorian months

# step 4- eth to greg Conversion helper
eth_to_greg <- function(eth_year, eth_month_num, eth_day = 1) {
  greg_year <- ifelse(eth_month_num >= 1 & eth_month_num <= 4,
                      eth_year + 7,   # Meskerem–Tahsas → EC + 7
                      eth_year + 8)   # Tir–Pagume → EC + 8
  
  greg_months <- c(10,11,12,1,2,3,4,5,6,7,8,9)
  greg_month  <- greg_months[eth_month_num]
  
  as.Date(sprintf("%04d-%02d-%02d", greg_year, greg_month, eth_day))
}

# Apply the conversion to mortality_q1_24_25
mortality_q1_24_25 <- mortality_q1_24_25 %>%
  mutate(
    eth_month = str_extract(period, "[A-Za-z]+"),
    eth_year  = as.integer(str_extract(period, "[0-9]+")),
    eth_month_num = match(eth_month, eth_months),
    greg_date = eth_to_greg(eth_year, eth_month_num, 1))

#----------------------------------------------------------------------------------------
#georgaphic cleaning
unique(mortality_q1_24_25$organisation_unit)

#creating vector for region
region <- c("Gambella Region", "Sidama Region","Oromia Region",
            "Afar Region", "South Ethiopia Region", "Tigray Region",
            "Somali Region","Central Ethiopian region", "Amhara Region",
            "South West Ethiopia Region", "Harari Region", 
            "Benishangul Gumuz Regional Health Bureau", 
            "Addis Ababa City Administration", "Dire Dawa City Administration")

#rename org unit name to region and cleaning regional names
mortality_q1_24_25_clean <- mortality_q1_24_25 |>
  filter(organisation_unit %in% region) |>
  rename(region= organisation_unit) |>
  mutate(region= gsub("Region", "", region),
         region= gsub("region", "", region),
         region= gsub("City Administration", "" , region),
         region= gsub("al Health Bureau" , "", region),
         region= gsub("Ethiopian", "", region),
         region= gsub("Ethiopia", "", region),
         region= gsub("  ", " ", region),
         region= str_trim(region))

unique(mortality_q1_24_25_clean$region)

#lets check if there are regions in the hmis that are not in the geo lookup
data.frame(region= unique(mortality_q1_24_25_clean$region)) |>
  filter(!region %in% unique(geo_lookup$region)) #0

#keeping only the cols i want
mortality_q1_24_25_clean <- mortality_q1_24_25_clean |>
  mutate(year= year(greg_date))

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
         pop_2025= round(pop_2024*(1.0266^1),0),
         pop_2026= round(pop_2025*(1.0266^1),0))|>
  pivot_longer(cols= starts_with("pop"), 
               names_to = "year", 
               values_to = "population") |>
  mutate(year = as.numeric(gsub("pop_", "", year))) 

#aggregating the population at region level
geo_lookup_long <- geo_lookup_long |>
  group_by(region, year) |>
  summarise(population= sum(population, na.rm = T), .groups = "drop")
#----------------------------------------------------------------------
#below are the codes i rewrite after gudisa's suggesion to reevaluate
# aggregating the mortality hmis at regional level and filtering the
# required data elements only
mortality_data_fin <- mortality_q1_24_25_clean |>
  filter(data_type != "Presumed", 
         departments_opd_ipd_categories == "IPD",
         outcome_morbidity_mortality == "Mortality") |>
  #mutate(quarter_eth = case_when(eth_year == 2016 & eth_month %in% c("Nehase", "Hamle") ~ "Q1-2017",
                                 #eth_year== 2017 & eth_month == "Meskerem" ~ "Q1-2017",
                                 #eth_year == 2017 & eth_month %in% c("Nehase", "Hamle") ~ "Q1-2018",
                                 #eth_year== 2018 & eth_month == "Meskerem" ~ "Q1-2018",
                                 #TRUE ~ NA_character_))|>
  group_by(region, year) |>
  summarise(total_death = sum(value, na.rm = T), .groups = "drop")

# left joining the population data to the mortality data fin
mortality_data_fin_pop <- mortality_data_fin |>
  left_join(geo_long_agg, by= c("region", "year"))

# plotting death per 100000
mortality_data_fin_pop |>
  #mutate(factor(quarter_eth, levels = c("Q1-2017", "Q1-2018")))|>
  filter(year<2026)|>
  group_by(year)|>
  summarise(total_death = sum(total_death, na.rm = T),
            population= sum(population))|>
  mutate(death_per_100000 = round(total_death/population*100000, 2),
         year= factor(year))|>
  ggplot(aes(x= year, y= death_per_100000, group = 1)) +
  geom_col(fill = "cyan4")+
  geom_text(
    aes(label = death_per_100000),
    vjust = -0.6,                # move text upward
    size = 3,
    fontface = "bold"
  )+
  theme_minimal()
#---------------------------------------------------------------------
#lets left join the long shape file with the hmis
hmis_pop_data_integrated <- mortality_q1_24_25_clean |>
  left_join(geo_lookup_long, by= c("region", "year")) |>
  mutate(quarter_eth = case_when(eth_year == 2016 & eth_month %in% c("Nehase", "Hamle") ~ "Q1-2017",
                                 eth_year== 2017 & eth_month == "Meskerem" ~ "Q1-2017",
                                 eth_year == 2017 & eth_month %in% c("Nehase", "Hamle") ~ "Q1-2018",
                                 eth_year== 2018 & eth_month == "Meskerem" ~ "Q1-2018",
                                 TRUE ~ NA_character_))

unique(hmis_pop_data_integrated$quarter_eth)

#saving the cleaned Tikimt hmis
write_csv(hmis_pop_data_integrated, "data/processed/data_for_house_of_representatives.csv")

# analysis
# total malaria death rate per 100000 (summing the population-not right)
hmis_pop_data_integrated |>
  filter(departments_opd_ipd_categories == "IPD",
         data_type !="Presumed",
         outcome_morbidity_mortality== "Mortality")|>
  group_by(quarter_eth)|>
  summarise(total_death = sum(value, na.rm = T),
            pop = sum(population))|>
  mutate(death_rate = round((total_death/pop) * 100000,2))|>
  select(quarter_eth, death_rate)|>
  ggplot(aes(x= quarter_eth, y= death_rate))+
  geom_col(fill = "cyan3")+
  geom_text(aes(label = death_rate), vjust = -1, size = 5, fontface = "bold") + 
  labs(title = "Malaria-related death trend",
       subtitle = "comparison between Q1-2017 & Q1-2018",
       x= "Month_year",
       y= "Death rate (per 100000)")+
  theme_minimal()

ggsave("data/death per 100000 in q1 2017 vs q1 2018.png",
       width = 10, height = 8)


#line graph of the total number of death
hmis_pop_data_integrated |>
  filter(departments_opd_ipd_categories == "IPD",
         outcome_morbidity_mortality == "Mortality") |>
  mutate(period = factor(period,
                         levels = c("Hamle 2016", "Nehase 2016",
                                    "Meskerem 2017",
                                    "Hamle 2017", "Nehase 2017",
                                    "Meskerem 2018"))) |>
  group_by(period) |>
  summarise(total_death = sum(value, na.rm = T)) |>
  ggplot(aes(x = period, y = total_death))+
  geom_col(fill= "cyan3")+
  geom_text(aes(label = total_death), vjust = -1, size = 4, fontface = "bold") + 
  labs(title = "Malaria-related IPD death count trend",
       subtitle = "comparison between Q1-2017 & Q1-2018",
       x= "Period",
       y= "Count")+
  theme_minimal()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
ggsave("data/death abs numberin q1 2017 vs q1 2018.png",
       width = 10, height = 8)
