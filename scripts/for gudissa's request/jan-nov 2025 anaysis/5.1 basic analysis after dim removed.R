rm(list = ls())

#libraries
library(tidyverse)

# reading the required data
jan_nov_2025_hmis <- read_csv("data/processed/for gudissa's request/jan-nov-2025 hmis/jan-nov-zone-cleaned-pop-integrated-latest-no dim.csv")

unique(jan_nov_2025_hmis$month_year)

# total suspect
jan_nov_2025_hmis |>
  filter(data_type %in% c("presumed", "tested")) |>
  #mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
  #age_group %in% c("5 - 14", "15 - 29", 
  # "30 - 64", "65+") ~ "5 yrs & above",
  #T ~ age_group)) |>
  summarise(suspect_cases = sum(value, na.rm = T), .groups = "drop")

# total tested
jan_nov_2025_hmis |>
  filter(data_type == "tested") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases 
jan_nov_2025_hmis |>
  filter(data_type == "positives") |>
  group_by(region) |>
  summarise(total_cases = sum(value, na.rm = T)) |>
  mutate(total_cum = sum(total_cases, na.rm = T),
         prop =total_cases/total_cum) |>
  arrange(desc(total_cases))

# total cases (conf + presumed)
jan_nov_2025_hmis |>
  filter(data_type %in% c("positives", "presumed")) |>
  summarise(total_cases = sum(value, na.rm = T))

# total death
jan_nov_2025_hmis |>
  filter(outcome == "Mortality",
         department == "IPD",
         data_type != "presumed") |>
  group_by(region) |>
  summarise(total_death = sum(value, na.rm = T)) |>
  arrange(desc(total_death))

# denominator for CFR
jan_nov_2025_hmis |>
  filter(data_type %in% c("pf_conf", "pv_conf", "po_conf", "pm_conf",
                          "mixed_conf"))|>
  summarise(total_death = sum(value, na.rm = T))

# pf proportion
by_spp <- jan_nov_2025_hmis |>
  filter(data_type %in% c("pf_conf", "pv_conf", "po_conf", "pm_conf",
                          "mixed_conf"))|>
  mutate(total_spp = sum(value)) |>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  group_by(greg_year) |>
  summarise(total_pf = sum(pf_conf, na.rm = T),
            total_spp = first(total_spp)) |>
  mutate(pf_prop = total_pf/total_spp) # 59.3%
    

# total cases fro disease data elements
jan_nov_2025_hmis |>
  filter(data_type %in% c("pf_conf", "pv_conf", "po_conf", "pm_conf",
                          "mixed_conf")) |>
  summarise(total_spp <- sum(value, na.rm = T))


# incidence national
jan_nov_2025_hmis |>
  filter(data_type == "positives") |>
  group_by(region) |>
  summarise(total_pop = first(population),
            total_cases = sum(value, na.rm = T)) |>
  summarise(total_pop = sum(total_pop, na.rm = T),
            total_cases = sum(total_cases, na.rm = T)) |>
  mutate(incidence_per_1000 = total_cases/total_pop *1000)

# incidence regional
jan_nov_2025_hmis |>
  filter(data_type == "positives") |>
  group_by(region) |>
  summarise(total_pop = first(population),
            total_cases = sum(value, na.rm = T)) |>
  mutate(incidence_per_1000 = total_cases/total_pop *1000) |>
  arrange(desc(incidence_per_1000))
  