 
#libraries
library(tidyverse)


#reading the HMIS files
# 1. all data elements
all_de_jul_nov <- read_csv("data/raw/for dashboard/jul-nov/all data jul-nov2.csv")

# 2. disease data elements only
disease_de_jul_nov <- read_csv("data/raw/for dashboard/jul-nov/disease only jul-nov2.csv")


# changing the hmis to long format
# all data elements
all_de_jul_nov <- all_de_jul_nov |>
  pivot_longer(cols = contains(c("ESV", "RDT")),
               names_to = "data_type",
               values_to = "value")


# disease data elements
disease_de_jul_nov <- disease_de_jul_nov |>
  pivot_longer(cols = contains(c("ESV")),
               names_to = "data_type",
               values_to = "value")


#checking the column names
names(all_de_jul_nov)
names(disease_de_jul_nov)

# Remove disease elements from diseaseonly dataset 
disease_elements <- unique(disease_de_jul_nov$data_type)

#extracting dde(disease data elements) from the all data element dataset
all_dat_dde_extracted <- all_de_jul_nov %>% 
  filter(!data_type %in% disease_elements)


#STEP 3: Now bind the disease data and all dat dde extracted dataset 
final_hmis <- bind_rows(
  all_dat_dde_extracted,
  disease_de_jul_nov
)


# checking the column names ofthe final hmis
names(final_hmis)

final_hmis <- final_hmis |>
  rename(period = periodname) |>
  filter(!is.na(zone))


# saving the combined dataset
write_csv(final_hmis, "data/raw/for dashboard/combined-hmis-july-oct-2025_latest.csv")
