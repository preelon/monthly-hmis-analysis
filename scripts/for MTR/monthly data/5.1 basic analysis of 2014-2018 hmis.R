rm(list = ls())

# this script aims to perform some basic analysis on the hmis data
# hmis data downloaded on Jan 12, 2025 @ 3pm

#libraries
library(tidyverse)
library(scales)

options(scipen =999)

# reading the required data
monthly_hmis_2014_2018 <- read_csv("data/processed/for mtr/2014_2018_monthly_hmis_fin_for_analysis.csv")


unique(monthly_hmis_2014_2018$greg_year)
unique(monthly_hmis_2014_2018$eth_fiscal_year)

# total suspect, total cases, total confirmed cases, total death
monthly_hmis_2014_2018 |>
  filter(data_type %in% c("presumed", "tested")) |>
  #mutate(age_group = case_when(age_group %in% c("<1", "1 - 4") ~ "under 5 yrs",
  #age_group %in% c("5 - 14", "15 - 29", 
  # "30 - 64", "65+") ~ "5 yrs & above",
  #T ~ age_group)) |>
  summarise(suspect_cases = sum(value, na.rm = T), .groups = "drop")

# total tested
monthly_hmis_2014_2018 |>
  filter(data_type == "tested") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases 
monthly_hmis_2014_2018 |>
  filter(data_type == "positives") |>
  summarise(total_test = sum(value, na.rm = T))

# confirmed cases by year
monthly_hmis_2014_2018 |>
  filter(data_type == "positives") |>
  group_by(eth_fiscal_year) |>
  summarise(total_confirmed = sum(value, na.rm = T))

# total cases (conf + presumed)
monthly_hmis_2014_2018 |>
  filter(data_type %in% c("positives", "presumed")) |>
  summarise(total_cases = sum(value, na.rm = T))

# total cases (conf + presumed) by year
monthly_hmis_2014_2018 |>
  filter(data_type %in% c("positives", "presumed")) |>
  group_by(eth_fiscal_year) |>
  summarise(total_cases = sum(value, na.rm = T))

# malaria related-deaths
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality") |>
  summarise(total_death = sum(value, na.rm = T)) #2246

# malaria related-deaths by year
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality") |>
  group_by(eth_fiscal_year) |>
  summarise(total_death = sum(value, na.rm = T))
  
 
# malaria related-deaths by eth year
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality") |>
  group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2015 EFY)
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2014 & eth_month >= 11) |
      (eth_year == 2015 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2016 EFY)
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2015 & eth_month >= 11) |
      (eth_year == 2016 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))

# malaria related-deaths by eth fiscal year (2017 EFY)
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality")|>
  filter(
    (eth_year == 2016 & eth_month >= 11) |
      (eth_year == 2017 & eth_month <= 10)) |>
  #group_by(eth_year) |>
  summarise(total_death = sum(value, na.rm = T))


# cases by efy
monthly_hmis_2014_2018 |>
  filter(data_type == "positives") |>
  group_by(eth_fiscal_year) |>
  summarise(total_confirmed = sum(value, na.rm = T))

# deaths by efy
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality") |>
  group_by(eth_fiscal_year) |>
  summarise(total_death = sum(value, na.rm = T))


# reading the strategic affair's pop data
sa_pop <- read_csv("data/for mtr/strategic affair pop data.csv")

# changing the sa pop data into long form
sa_pop <- sa_pop |>
  pivot_longer(cols = c("2015", "2016", "2017", "2018"),
               names_to = "eth_fiscal_year",
               values_to = "sa_pop")

# extracting at risk pop (considering 69%)
sa_pop <- sa_pop |>
  mutate(at_risk_pop =round(sa_pop * 0.69, 0)) |>
  filter(region != "National") |>
  mutate(eth_fiscal_year = as.numeric(eth_fiscal_year))

# joining the sa pop to the hmis data
monthly_hmis_2014_2018 <- monthly_hmis_2014_2018 |>
  left_join(sa_pop, by= c("region", "eth_fiscal_year"))

# calculating national api (i use manual copy of the national pop because
#the some of the regions is not equal to the total national)
national_pop = tibble(eth_fiscal_year= c(2015:2018),
                      sa_pop = c(107851660,108260423,109657309,114172751)) 

# aggregating the positive data by efy
monthly_pos_hmis_agg <- monthly_hmis_2014_2018  |>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(tpr = positives/tested*100,
         adjusted_pos = round(positives + (presumed*tpr), 0))|>
  pivot_longer(cols = c("pv_conf", "pf_conf", "pm_conf", "po_conf",
                        "tested", "positives","mortality", "presumed",
                        "adjusted_pos", "mixed_conf"),
               names_to = "data_type",
               values_to = "value") |>
  filter(data_type == "adjusted_pos",
         eth_fiscal_year > 2014) |>
  group_by(eth_fiscal_year) |>
  summarise(total_pos = sum(value, na.rm = T)) |>
  left_join(national_pop, by = c("eth_fiscal_year")) |>
  mutate(at_risk_pop = sa_pop*0.69)


# national api by efy
monthly_pos_hmis_agg |>
  mutate(national_api = total_pos/at_risk_pop*1000) |>
  select(eth_fiscal_year, national_api)

# saving this hmis
write_csv(monthly_hmis_2014_2018, "data/processed/for mtr/2014_2018_monthly_hmis_shared.csv")

# national mortality per 100000
# aggregating the positive data by efy
monthly_mortality_hmis_agg <- monthly_hmis_2014_2018  |>
  filter(data_type == "mortality",
         eth_fiscal_year > 2014) |>
  group_by(eth_fiscal_year) |>
  summarise(total_death = sum(value, na.rm = T)) |>
  left_join(national_pop, by = c("eth_fiscal_year")) |>
  mutate(at_risk_pop = sa_pop*0.69)

# death per 100000
monthly_mortality_hmis_agg |>
  mutate(death_per_100000_national = total_death/at_risk_pop*100000) |>
  select(eth_fiscal_year, death_per_100000_national)


# trends requested for MTR
# 1.  Trend of Malaria Attributed Deaths in Ethiopia  (per 100000)
monthly_mortality_hmis_agg |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2015, 2016, 2017, 2018))) |>
  mutate(death_per_100000_national = total_death/at_risk_pop*100000) |>
  ggplot(aes(x= eth_fiscal_year, y= death_per_100000_national, group = 1)) +
  geom_line(linewidth = 1, colour = "cyan4") +
  geom_point() +
  geom_text(
    aes(label = round(death_per_100000_national, 2)),
    vjust = -0.5,
    hjust = -0.2,
    size = 3.5,
    fontface = "bold"
  ) +
  labs(title = "Malaria deaths per 100000 at risk population",
       subtitle = "2015-2018",
       x= "EFY",
       y= "Death (per 100000)") +
  theme_minimal()

ggsave("output/for mtr/1. malaria death per 100000.png",
       height = 10, width = 6)

# death absolute count
monthly_mortality_hmis_agg |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2015, 2016, 2017, 2018))) |>
  ggplot(aes(x= eth_fiscal_year, y= total_death, group = 1)) +
  geom_line(linewidth = 1) +
  geom_point() +
  geom_text(
    aes(label = total_death),
    vjust = -0.5,
    hjust = -0.3,
    size = 3.5,
    fontface = "bold"
  ) +
  labs(title = "Number of Malaria deaths trend",
       subtitle = "2015-2018",
       x= "EFY",
       y= "Count") +
  theme_minimal()

ggsave("output/for mtr/1.1. malaria death count trend.png",
       height = 10, width = 6)

# data for all cause death taken from HMIS  on 13, jan 2025 @ 9pm
# data element used = MS_total inpatient death by time
# 2.Trend of non-malaria death versus malaria death in Ethiopia
# we don't know pure non-malaria deaths, we can take total inpatient death-
# total malaria death as a proxy though
tibble(eth_fiscal_year = c(2015, 2016, 2017, 2018), 
                           all_cause_death = c(12496, 24938, 30240, 9813),
                           malaria_death = c(306, 736, 742, 295)) |>
  mutate(non_malaria_death = all_cause_death - malaria_death) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2015, 2016, 2017, 2018))) |>
  pivot_longer(cols = c("malaria_death", "non_malaria_death"),
               names_to = "death_causes",
               values_to = "count")|>
  ggplot(aes(x= eth_fiscal_year, y= count, colour = death_causes, group = death_causes)) +
  geom_line(linewidth = 1)+
  geom_point(size = 1.5) +
  geom_text(
    aes(label = count),
    vjust = -0.5,
    hjust = -0.3,
    size = 3.5,
    fontface = "bold") +
  facet_wrap(~ death_causes, scales = "free_y") +
  theme_minimal()

ggsave("output/for mtr/2. non-malaria death vs malaria-death trend.png",
       height = 10, width = 6)


# data for all cause death taken from HMIS  on 13, jan 2025 @ 9;20pm
# data element used = MS_inpatient admission
# 3. Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia
tibble(eth_fiscal_year = c(2015, 2016, 2017, 2018), 
       all_inpatients = c(1623192, 1835505, 2017385, 728539),
       malaria_inpatients = c(44207, 102922, 107295, 27306)) |>
  mutate(non_malaria_inpatients = all_inpatients - malaria_inpatients) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2015, 2016, 2017, 2018))) |>
  pivot_longer(cols = c("malaria_inpatients", "non_malaria_inpatients"),
               names_to = "inpatient_causes",
               values_to = "count") |>
  ggplot(aes(x = eth_fiscal_year, y= count, group = inpatient_causes)) +
  geom_line(linewidth=1) +
  geom_point()+
  geom_text(
    aes(label = count),
    vjust = -0.5,
    hjust = -0.3,
    size = 3.5,
    fontface = "bold") +
  facet_wrap(~ inpatient_causes, scales = "free_y") +
  theme_minimal()

ggsave("output/for mtr/3. non-malaria inpatient cases vs malaria inpatient cases trend.png",
       height = 10, width = 6)

# 4.  Trend of suspected, presumed/confirmed malaria cases, 
# % suspected tested 
monthly_hmis_2014_2018 |>
  select(eth_fiscal_year, region, data_type, value) |>
  group_by(eth_fiscal_year, data_type)|>
  summarise(value = sum(value, na.rm = T))|>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(suspect = presumed + tested,
         tested_suspects_pct = round(tested/suspect*100,1),
         total_cases = presumed + positives) |>
  pivot_longer(cols = c("pf_conf", "pv_conf", "po_conf", "pm_conf", 
                        "tested", "positives", "mortality", "suspect", "mixed_conf",
                        "presumed", "tested_suspects_pct", "total_cases"),
               names_to = "data_type",
               values_to = "count") |>
  filter(data_type %in% c("suspect", "total_cases","tested_suspects_pct" )) |>
  ggplot(aes(x= eth_fiscal_year, y= count, group = data_type)) +
  geom_line(linewidth = 1) +
  geom_point() +
  geom_text(
    aes(label = count),
    vjust = -0.5,
    hjust = -0.3,
    size = 3.5,
    fontface = "bold") +
  facet_wrap(~ data_type, scales = "free_y") +
  theme_minimal()

ggsave("output/for mtr/4. suspected, total cases and tested suspect pct trend.png",
       height = 10, width = 6)


# data for all cause death taken from HMIS  on 13, jan 2025 @ 9pm
# data element used = MS_number of outpatient visits  
# Trend of non-malaria OPD versus confirmed malaria OPD in Ethiopia
tibble(eth_fiscal_year = c(2015, 2016, 2017, 2018), 
       all_opds = c(158442619, 190051785, 242033853, 93025363),
       malaria_opds = c(2754303, 5253766, 7479318, 2375937)) |>
  mutate(non_malaria_opds = all_opds - malaria_opds) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2015, 2016, 2017, 2018))) |>
  pivot_longer(cols = c("malaria_opds", "non_malaria_opds"),
               names_to = "opd_visit_causes",
               values_to = "count") |>
  ggplot(aes(x= eth_fiscal_year, y=count, group =opd_visit_causes))+
  geom_line(linewidth= 1)+
  geom_point()+
  geom_text(aes(label = count),
            vjust = -0.5,
            hjust = -0.3,
            size = 3.5,
            fontface = "bold")+
  facet_wrap(~opd_visit_causes, scales = "free_y") +
  theme_minimal()

ggsave("output/for mtr/5. non-malaria opd vs malaria opd cases trend.png",
       height = 10, width = 6)

# Trend and contribution of P. falciparum Vs. P. vivax 
# among Confirmed Malaria Cases
monthly_hmis_2014_2018 |>
  select(eth_fiscal_year, region, data_type, value) |>
  group_by(eth_fiscal_year, data_type)|>
  summarise(value = sum(value, na.rm = T))|>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(total_disease_report = pf_conf + pv_conf + pm_conf + po_conf +
           mixed_conf,
         pv_prop = round(pv_conf/total_disease_report*100,1),
         pf_prop = round(pf_conf/total_disease_report*100,1)) |>
  pivot_longer(cols = c("pf_conf", "pv_conf", "po_conf", "pm_conf", 
                        "tested", "positives", "mortality", "mixed_conf",
                        "presumed",
                        "pv_prop", "pf_prop"),
               names_to = "data_type",
               values_to = "count") |>
  filter(data_type %in% c("pf_prop", "pv_prop")) |>
  ggplot(aes(x=eth_fiscal_year, y= count, group = data_type, colour = data_type)) +
  geom_line(linewidth = 1)+
  geom_point()+
  geom_text(aes(label = count),
            vjust = -0.5,
            hjust = -0.3,
            size = 3.5,
            fontface = "bold")+
  #facet_wrap(~data_type, scales = "free_y") +
  theme_minimal()

ggsave("output/for mtr/6. pf pv proportion (contribution) trend.png",
       height = 10, width = 6)


# Change in estimated malaria incidence and mortality rates, 
# 2001–2024 (Source: WMR 2025)
who_data <-tibble(year= c(2001:2024),
       confirmed_cases = c(392377, 427795, 463797,578904, 538942, 447780,
                           451816,458561, 1036316, 1196829,1480360,1692578,
                           2645454, 2118815,1867059,1718504,1530739, 962087,
                           904495, 1449828,1334732,1673715, 3090365,4135462),
       presumed = c(2162937, 2501889, 3118300, 4591710, 3363015,  2590785,
                    2105336, 2074084, 2458303,2910567,2069253, 2184167,670559,
                    395048, 307648,244492, 225009, 244804,111297, 98400, 87821,
                    101340,87082, 145069),
       tpr = c(0.461, 0.384, 0.459,0.441, 0.395, 0.57, 0.611,0.465, 0.449,
               0.477, 0.433, 0.448, 0.309,0.3, 0.329,0.27,0.245,0.17,0.137,
               0.205, 0.219, 0.238, 0.277, 0.288),
       estimated_death = c(21343, 20217, 21797, 23117, 16511,  14955, 12409,
                           10808, 16003, 18909, 16648, 19915, 26097, 22273,
                           21051, 15473, 12046, 6500, 5708, 9424,8041, 10570,
                           18567, 22360),
       reported_death = c(1681, 1607, 2138, 3327, 1086, 1357,
                          991, 1169, 1121, 1581, 936, 1621, 358,
                          213, 662, 510, 356, 158, 213, 173,
                          175, 180, 296, 1470),
       pop_un= c(69487762, 71635517,  73832663, 76077206, 78367470, 80703490,
                 83103217, 85543668,  88007636, 90538513, 93149970, 95798767,
                 98438751, 101115609,103867134, 106718162,109666481, 112664152,
                 115737382, 118917671,122138588, 125384286, 128691692, 132059767)) |>
  mutate(
    adj_pos = presumed * tpr,
    pop_atrisk = pop_un * 0.68,
    api = round(adj_pos / pop_atrisk * 1000, 1),
    estimated_death_per_100000 = round(estimated_death / pop_atrisk * 100000, 1),
    reported_death_per_100000 = round(reported_death/ pop_atrisk * 100000, 1)
  )

# trend based on WHO data
who_data |>
  pivot_longer(cols = c("api", "estimated_death_per_100000","reported_death_per_100000"),
               names_to = "indicators",
               values_to = "value")|>
  ggplot(aes(x= year, y= value, group = indicators, colour = indicators))+
  geom_line(linewidth = 1)+
  geom_point()+
  geom_text(aes(label = value),
            vjust = -0.5,
            hjust = -0.3,
            size = 2.5,
            fontface = "bold")+
  labs(title = "WHO data drived API & Mortality per 100000 trend",
       subtitle = "2001-2024",
       x = "Value",
       y= "Year (GC)")+
  theme_minimal()

ggsave("output/for mtr/7. API and Death trend based on WHO 24 year data.png",
       height = 10, width = 6)

#--------------------------------------------------------------------------
# plotting based on the previous plot
# 1. malaria attributed death
monthly_hmis_2014_2018 |>
  filter(data_type == "mortality") |>
  group_by(eth_fiscal_year) |>
  summarise(total_death= sum(value, na.rm = T))
  
# creating a tibble of efy and death for all year
death_dat <- tibble(
  efy = 2012:2017,
  gcyear = 2019:2024,
  death_count = c(213, 212, 132, 180, 736,742),
  death_per_100000 = c(0.32, 0.4, 0.25, 0.33,0.99, 0.98)
)

scale_factor_a <- max(death_dat$death_count) / max(death_dat$death_per_100000)
bar_width <- 0.5

ggplot(death_dat, aes(x = gcyear)) +
  
  # Shading for NSP period
  annotate(
    "rect",
    xmin = min(death_dat$gcyear) - bar_width / 2,
    xmax = 2022 + bar_width / 2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Bars: malaria death count mapped to legend
  geom_col(
    aes(y = death_count, fill = "Absolute deaths"),
    width = bar_width,
    alpha = 0.8
  ) +
  
  geom_text(
    aes(y = death_count, label = comma(death_count)),
    vjust = -0.4,
    hjust = 1.7,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: deaths per 100k mapped to legend
  geom_line(
    aes(y = death_per_100000 * scale_factor_a, color = "Deaths per 100,000"),
    linewidth = 1.2
  ) +
  
  geom_point(
    aes(y = death_per_100000 * scale_factor_a, color = "Deaths per 100,000"),
    size = 2
  ) +
  
  geom_text(
    aes(
      y = death_per_100000 * scale_factor_a,
      label = death_per_100000,
      color = "Deaths per 100,000"
    ),
    vjust = -1,
    hjust = 0.6,
    size = 5,
    fontface = "bold"
  ) +
  
  scale_x_continuous(breaks = death_dat$gcyear) +
  
  # Dual axis
  scale_y_continuous(
    name = "Number of deaths",
    sec.axis = sec_axis(
      ~ . / scale_factor_a,
      name = "Deaths per 100,000 at risk population"
    )
  ) +
  
  # Manual colors for legend
  scale_fill_manual(name = "", values = c("Absolute deaths" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Deaths per 100,000" = "#DD8452")) +
  
  labs(
    x = "Year",
    title = "Malaria Deaths: Absolute Numbers and Mortality Rate"
  ) +
  
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.1. malaria attributed death.jpg",
       height = 8, width = 12)


# 2. Trend of non-malaria death versus malaria death in Ethiopia (2019 to 2014)
death_cause_dat <- tibble(
  eth_fiscal_year = 2012:2017,
  greg_year = 2019:2024,
  all_cause_death = c(41830, 21810, 21829, 50188, 24938, 30240),
  malaria_death   = c(213, 212, 132, 180, 736, 742)
) |>
  mutate(
    non_malaria_death = all_cause_death - malaria_death,
    greg_year = factor(
      greg_year,
      levels = 2019:2024
    )
  )

# Scaling factor for secondary axis
scale_factor_d <- max(death_cause_dat$non_malaria_death) / max(death_cause_dat$malaria_death)


end_pos <- which(levels(death_cause_dat$greg_year) == end_year)

# bar non-malaria, line malaria graph 
ggplot(death_cause_dat, aes(x = greg_year)) +
  annotate(
    "rect",
    xmin = 0.5,
    xmax = end_pos + bar_width / 2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  )+
  
  # Bars: non-malaria deaths
  geom_col(
    aes(y = non_malaria_death),
    fill = "#008B8B",
    width = 0.6,
    alpha = 0.85
  ) +
  
  # Bar labels
  geom_text(
    aes(y = non_malaria_death, label = scales::comma(non_malaria_death)),
    vjust = -0.3,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: malaria deaths (scaled)
  geom_line(
    aes(y = malaria_death * scale_factor_d, group = 1),
    color = "#DD8452",
    linewidth = 1.2
  ) +
  
  geom_point(
    aes(y = malaria_death * scale_factor_d),
    color = "#DD8452",
    size = 2.8
  ) +
  
  # Line point labels
  geom_text(
    aes(
      y = malaria_death * scale_factor_d,
      label = malaria_death
    ),
    vjust = -1,
    hjust = -0.5,
    color = "#DD8452",
    size = 5,
    fontface = "bold"
  ) +
  
  scale_y_continuous(
    name = "Number of non-malaria deaths",
    sec.axis = sec_axis(
      ~ . / scale_factor_d,
      name = "Number of malaria deaths"
    )
  ) +
  
  labs(
    x = "Year",
    title = "Trend of non-malaria death versus malaria death in Ethiopia 2019-2024"
  ) +
  
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.2. non-malaria death versus malaria death.jpg",
       height = 8, width = 12)

df_plot <- death_cause_dat |>
  select(greg_year, non_malaria_death, malaria_death) |>
  pivot_longer(
    cols = c(non_malaria_death, malaria_death),
    names_to = "cause",
    values_to = "count"
  ) |>
  mutate(
    type = ifelse(cause == "non_malaria_death", "bar", "line")
  )

bar_width <- 0.6
scale_factor <- max(death_cause_dat$non_malaria_death) / max(death_cause_dat$malaria_death)

ggplot(death_cause_dat, aes(x = greg_year)) +
  annotate(
    "rect",
    xmin = 0.5,
    xmax = end_pos + bar_width / 2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  )+
  
  # Bars: non-malaria deaths with legend
  geom_col(
    aes(y = non_malaria_death, fill = "Non-malaria deaths"),
    width = bar_width,
    alpha = 0.85
  ) +
  
  geom_text(
    aes(y = non_malaria_death, label = scales::comma(non_malaria_death)),
    vjust = -0.3,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: malaria deaths with legend
  geom_line(
    aes(y = malaria_death * scale_factor, color = "Malaria deaths", group = 1),
    linewidth = 1.2
  ) +
  
  geom_point(
    aes(y = malaria_death * scale_factor, color = "Malaria deaths"),
    size = 2.8
  ) +
  
  geom_text(
    aes(
      y = malaria_death * scale_factor,
      label = malaria_death
    ),
    vjust = -1,
    hjust = -0.5,
    color = "#DD8452",
    size = 5,
    fontface = "bold"
  ) +
  
  # Axes
  scale_y_continuous(
    name = "Non-malaria deaths",
    sec.axis = sec_axis(~ . / scale_factor, name = "Malaria deaths")
  ) +
  
  # Legends for bar and line
  scale_fill_manual(name = "", values = c("Non-malaria deaths" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Malaria deaths" = "#DD8452")) +
  
  labs(x = "Year", 
       title = "Trend of non-malaria death versus malaria death in Ethiopia 2019-2024",
       subtitle = "shaded area = Previous NSP period") +
  
  theme_minimal() +
  theme(
    # Bold axis titles
    axis.title.x = element_text(face = "bold"),
    axis.title.y.left = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    
    # Bold axis numbers
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    
    legend.position = "bottom"
  )


ggsave("output/for mtr/1.2.1 non-malaria death versus malaria death.jpg",
height = 8, width = 12)


# Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia 2019-2024
inpatient_dat <- tibble(
  eth_fiscal_year = 2012:2017,
  greg_year = 2019:2024,
  all_inpatients = c(1197317, 889306, 922738, 2132962, 1835505, 2017385),
  malaria_inpatients = c(15307, 20972, 19140, 53882, 102922, 107295)
) |>
  mutate(non_malaria_inpatients = all_inpatients - malaria_inpatients) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, levels = 2012:2017)) |>
  pivot_longer(
    cols = c("malaria_inpatients", "non_malaria_inpatients"),
    names_to = "inpatient_causes",
    values_to = "count"
  )

# Scaling factor for secondary axis
scale_factor_i <- max(inpatient_dat$count[inpatient_dat$inpatient_causes == "non_malaria_inpatients"]) /
  max(inpatient_dat$count[inpatient_dat$inpatient_causes == "malaria_inpatients"])

bar_width <- 0.5


ggplot(inpatient_dat, aes(x = greg_year)) +
  
  # Shading for previous NSP period
  annotate(
    "rect",
    xmin = min(inpatient_dat$greg_year) - bar_width/2,
    xmax = end_year + bar_width/2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Bars: Non-malaria inpatients
  geom_col(
    data = inpatient_dat |> filter(inpatient_causes == "non_malaria_inpatients"),
    aes(y = count, fill = "Non-malaria inpatients"),
    width = bar_width,
    alpha = 0.85
  ) +
  
  # Bar value labels
  geom_text(
    data = inpatient_dat |> filter(inpatient_causes == "non_malaria_inpatients"),
    aes(y = count, label = scales::comma(count)),
    vjust = -0.4,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: Malaria inpatients
  geom_line(
    data = inpatient_dat |> filter(inpatient_causes == "malaria_inpatients"),
    aes(y = count * scale_factor_i, color = "Malaria inpatients", group = 1),
    linewidth = 1.2
  ) +
  
  geom_point(
    data = inpatient_dat |> filter(inpatient_causes == "malaria_inpatients"),
    aes(y = count * scale_factor_i, color = "Malaria inpatients"),
    size = 2.8
  ) +
  
  # Line value labels
  geom_text(
    data = inpatient_dat |> filter(inpatient_causes == "malaria_inpatients"),
    aes(y = count * scale_factor_i, label = count, color = "Malaria inpatients"),
    vjust = -1.2,
    size = 5,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_continuous(breaks = inpatient_dat$greg_year) +
  
  # Dual y-axis
  scale_y_continuous(
    name = "Number of non-malaria inpatients",
    sec.axis = sec_axis(~ . / scale_factor_i, name = "Number of malaria inpatients")
  ) +
  
  # Legend colors
  scale_fill_manual(name = "", values = c("Non-malaria inpatients" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Malaria inpatients" = "#DD8452")) +
  
  # Labels
  labs(
    x = "Year",
    title = "Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia 2019-2024",
    subtitle = "shaded area = previous NSP period"
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.3 non-malaria vs malaria inpatient.jpg",
       height = 8, width = 12)


# Trend of suspected, presumed/confirmed malaria cases, % suspected tested 
monthly_hmis_2014_2018 |>
  select(eth_fiscal_year, region, data_type, value) |>
  group_by(eth_fiscal_year, data_type)|>
  summarise(value = sum(value, na.rm = T))|>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(suspect = presumed + tested,
         tested_suspects_pct = round(tested/suspect*100,1),
         total_cases = presumed + positives) |>
  pivot_longer(cols = c("pf_conf", "pv_conf", "po_conf", "pm_conf", 
                        "tested", "positives", "mortality", "suspect", "mixed_conf",
                        "presumed", "tested_suspects_pct", "total_cases"),
               names_to = "data_type",
               values_to = "count") |>
  filter(data_type %in% c("suspect", "total_cases","tested_suspects_pct" ))

# lets prepare a tibble to incorporate the previous NSP data 
suspect_total_and_suspect_tested <-
  tibble(efy= 2012:2017,
         greg_year = c(2019:2024),
         suspect= c(5403951, 4040501, 4040501, 6590417,15421689, 28028106),
         presumed_and_confirmed_cases= c(993999, 1509182, 1220145,1612218, 5444936,10961917),
         confirmed_cases = c(904495, 1408067, 1133515,1534832,5292967,10804524)
         )

# Scaling factor for secondary axis
scale_factor_c <- max(suspect_total_and_suspect_tested$suspect) / max(suspect_total_and_suspect_tested$presumed_and_confirmed_cases)

bar_width <- 0.5

ggplot(suspect_total_and_suspect_tested, aes(x = greg_year)) +
  
  # Shading for previous NSP period
  annotate(
    "rect",
    xmin = min(suspect_total_and_suspect_tested$greg_year) - bar_width/2,
    xmax = end_year + bar_width/2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Bar: Suspected malaria cases
  geom_col(
    aes(y = suspect, fill = "Suspected cases"),
    width = bar_width,
    alpha = 0.85
  ) +
  
  # Bar labels
  geom_text(
    aes(y = suspect, label = scales::comma(suspect)),
    vjust = -0.4,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: Presumed & confirmed cases
  geom_line(
    aes(y = presumed_and_confirmed_cases * scale_factor_c, color = "Presumed & confirmed cases", group = 1),
    linewidth = 1.2
  ) +
  geom_point(
    aes(y = presumed_and_confirmed_cases * scale_factor_c, color = "Presumed & confirmed cases"),
    size = 2.8
  ) +
  #geom_text(
    #aes(y = presumed_and_confirmed_cases * scale_factor_c, label = scales::comma(presumed_and_confirmed_cases), color = "Presumed & confirmed cases"),
    #vjust = -1.6,
    #size = 4,
    #fontface = "bold"
  #) +
  
  # Line: Confirmed cases
  geom_line(
    aes(y = confirmed_cases * scale_factor_c, color = "Confirmed cases", group = 1),
    linewidth = 1.2
    #linetype = "dashed"
  ) +
  geom_point(
    aes(y = confirmed_cases * scale_factor_c, color = "Confirmed cases"),
    size = 2.8
  ) +
  geom_text(
    aes(y = confirmed_cases * scale_factor_c, label = scales::comma(confirmed_cases), color = "Confirmed cases"),
    vjust = 1.2,
    size = 5,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_continuous(breaks = suspect_total_and_suspect_tested$greg_year) +
  
  # Y-axis with secondary axis
  scale_y_continuous(
    name = "Suspected malaria cases",
    sec.axis = sec_axis(~ . / scale_factor_c, name = "Presumed & confirmed / Confirmed cases")
  ) +
  
  # Legend colors
  scale_fill_manual(name = "", values = c("Suspected cases" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Presumed & confirmed cases" = "#DD8452",
                                           "Confirmed cases" = "#882255")) +
  
  # Labels
  labs(
    x = "Year",
    title = "Trend of suspected, presumed & confirmed, and confirmed malaria cases (2019-2024)",
    subtitle = "shaded area - previous NSP period"
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )


ggsave("output/for mtr/1.4 suspectes, total malaria nad confirmed cases trend.jpg",
       height = 8, width = 12)


# confirmed and %suspected graph
# suspect
monthly_hmis_2014_2018 |>
  filter(data_type %in% c("presumed", "tested")) |>
  group_by(data_type, eth_fiscal_year) |>
  summarise(value = sum(value, na.rm = T)) |>
  pivot_wider(names_from = data_type, values_from = value) |>
  mutate(pct_sus_tested = round(tested/(presumed+tested)*100, 1))|>
  pivot_longer(cols = c(presumed, tested, pct_sus_tested),
               names_to = "data_type", 
               values_to = "value") 

# confirmed 
monthly_hmis_2014_2018 |>
  filter(data_type %in% c("positives")) |>
  group_by(eth_fiscal_year) |>
  summarise(total_conf = sum(value, na.rm = T), .groups = "drop")

# creating a df cor suspect and confirmed
conf_pct_test <- tibble(
  efy = 2012:2017,
  greg_year = 2019:2024,
  suspect_pct_tested = c(98.4, 97.5, 98.7, 98.8, 99, 99.4),
  conf_cases = c(904495, 1408067, 1171339,1547729,5292967, 10804524)
)

# Scaling factor for secondary axis
scale_factor_s <- max(conf_pct_test$conf_cases) / max(conf_pct_test$suspect_pct_tested)

bar_width <- 0.5

ggplot(conf_pct_test, aes(x = greg_year)) +
  
  # Shading for previous NSP period
  annotate(
    "rect",
    xmin = min(conf_pct_test$greg_year) - bar_width/2,
    xmax = end_year + bar_width/2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Bar: Confirmed cases
  geom_col(
    aes(y = conf_cases, fill = "Confirmed cases"),
    width = bar_width,
    alpha = 0.85
  ) +
  
  # Bar labels
  geom_text(
    aes(y = conf_cases, label = scales::comma(conf_cases)),
    vjust = -0.4,
    size = 4,
    fontface = "bold"
  ) +
  
  # Line: Suspect % tested
  geom_line(
    aes(y = suspect_pct_tested * scale_factor_s, color = "Suspect % tested", group = 1),
    linewidth = 1.2
  ) +
  geom_point(
    aes(y = suspect_pct_tested * scale_factor_s, color = "Suspect % tested"),
    size = 2.8
  ) +
  geom_text(
    aes(y = suspect_pct_tested * scale_factor_s, label = paste0(suspect_pct_tested, "%"), color = "Suspect % tested"),
    vjust = 1.5,
    size = 4,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_continuous(breaks = conf_pct_test$greg_year) +
  
  # Y-axis with secondary axis in percent
  scale_y_continuous(
    name = "Confirmed cases",
    sec.axis = sec_axis(~ . / scale_factor_s, name = "Suspect % tested", labels = function(x) paste0(x, "%"))
  ) +
  
  # Legend colors
  scale_fill_manual(name = "", values = c("Confirmed cases" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Suspect % tested" = "#DD8452")) +
  
  # Labels
  labs(
    x = "Year",
    title = "Confirmed Cases and % of suspect Tested (2019-2024)"
  ) +
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.5 pct suspect tested and total confirmed trend.jpg",
       height = 8, width = 12)


#  OPD visit causes
opd_visit <- tibble(eth_fiscal_year = c(2012:2017), 
       greg_year = c(2019:2024),
       all_opds = c(61185074, 38200370, 39477966, 43992487, 190051785, 242033853),
       malaria_opds = c(904495, 1408067,1171339, 1547729, 5253766, 7479318)) |>
  mutate(non_malaria_opds = all_opds - malaria_opds) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, 
                                  levels = c(2012:2017))) |>
  pivot_longer(cols = c("malaria_opds", "non_malaria_opds"),
               names_to = "opd_visit_causes",
               values_to = "count")

# Scaling factor for secondary axis
scale_factor_o <- max(opd_visit$count[opd_visit$opd_visit_causes == "non_malaria_opds"]) /
  max(opd_visit$count[opd_visit$opd_visit_causes == "malaria_opds"])


ggplot(opd_visit, aes(x = greg_year)) +
  
  # Shading for previous NSP period
  annotate(
    "rect",
    xmin = min(opd_visit$greg_year) - bar_width/2,
    xmax = end_year + bar_width/2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Bars: Non-malaria OPDs
  geom_col(
    data = opd_visit |> filter(opd_visit_causes == "non_malaria_opds"),
    aes(y = count, fill = "Non-malaria OPDs"),
    width = bar_width,
    alpha = 0.85
  ) +
  
  # Bar labels
  geom_text(
    data = opd_visit |> filter(opd_visit_causes == "non_malaria_opds"),
    aes(y = count, label = scales::comma(count)),
    vjust = 1.5,
    size = 5,
    fontface = "bold"
  ) +
  
  # Line: Malaria OPDs
  geom_line(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, color = "Malaria OPDs", group = 1),
    linewidth = 1.2
  ) +
  geom_point(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, color = "Malaria OPDs"),
    size = 2.8
  ) +
  geom_text(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, label = scales::comma(count), color = "Malaria OPDs"),
    vjust = -0.9,
    hjust = -0.1,
    size = 5,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_continuous(breaks = opd_visit$greg_year) +
  
  # Dual y-axis
  scale_y_continuous(
    name = "Non-malaria OPDs",
    sec.axis = sec_axis(~ . / scale_factor_o, name = "Malaria OPDs")
  ) +
  
  # Legend colors
  scale_fill_manual(name = "", values = c("Non-malaria OPDs" = "#008B8B")) +
  scale_color_manual(name = "", values = c("Malaria OPDs" = "#DD8452")) +
  
  # Labels
  labs(
    x = "Year",
    title = "Trend of non-malaria OPD versus confirmed malaria OPD in Ethiopia 2019-2024"
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    axis.title.y.left  = element_text(color = "#008B8B", face = "bold"),
    axis.title.y.right = element_text(color = "#DD8452", face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold"),
    axis.text.y.left = element_text(face = "bold"),
    axis.text.y.right = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.6 malaria vs non malaria opd.jpg",
       height = 8, width = 12)

# pv pf contribution
monthly_hmis_2014_2018 |>
  select(eth_fiscal_year, region, data_type, value) |>
  group_by(eth_fiscal_year, data_type)|>
  summarise(value = sum(value, na.rm = T))|>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(total_disease_report = pf_conf + pv_conf + pm_conf + po_conf +
           mixed_conf,
         pv_prop = round(pv_conf/total_disease_report*100,1),
         pf_prop = round(pf_conf/total_disease_report*100,1)) |>
  pivot_longer(cols = c("pf_conf", "pv_conf", "po_conf", "pm_conf", 
                        "tested", "positives", "mortality", "mixed_conf",
                        "presumed",
                        "pv_prop", "pf_prop"),
               names_to = "data_type",
               values_to = "pct") |>
  filter(data_type %in% c("pf_prop", "pv_prop"))


# constructing a tibble for pf and pv contributions
pf_pv_contribution <- tibble(eth_fiscal_year = c(2012:2017), 
                    greg_year = c(2019:2024),
                    pf_prop = c(82, 80, 78, 74, 64.5, 59.7),
                    pv_prop = c(18, 20, 22, 26, 34, 33.9))

ggplot(pf_pv_contribution, aes(x = greg_year)) +
  
  # Shading EXACTLY up to 2022 point
  annotate(
    "rect",
    xmin = min(pf_pv_contribution$greg_year),
    xmax = end_year,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  ) +
  
  # Pf line (solid)
  geom_line(
    aes(y = pf_prop, color = "P. falciparum"),
    linewidth = 1.2
  ) +
  geom_point(
    aes(y = pf_prop, color = "P. falciparum"),
    size = 2.8
  ) +
  geom_text(
    aes(y = pf_prop, label = paste0(pf_prop, "%"), color = "P. falciparum"),
    vjust = -1.2,
    size = 5,
    fontface = "bold"
  ) +
  
  # Pv line (solid)
  geom_line(
    aes(y = pv_prop, color = "P. vivax"),
    linewidth = 1.2
  ) +
  geom_point(
    aes(y = pv_prop, color = "P. vivax"),
    size = 2.8
  ) +
  geom_text(
    aes(y = pv_prop, label = paste0(pv_prop, "%"), color = "P. vivax"),
    vjust = 1.6,
    size = 5,
    fontface = "bold"
  ) +
  
  # Axes
  scale_x_continuous(breaks = pf_pv_contribution$greg_year) +
  scale_y_continuous(
    name = "Proportion of malaria cases (%)",
    limits = c(0, 100)
  ) +
  
  # Colors & legend
  scale_color_manual(
    name = "",
    values = c(
      "P. falciparum" = "#DD8452",
      "P. vivax" = "#008B8B"
    )
  ) +
  
  labs(
    x = "Year",
    title = "Contribution of P. falciparum and P. vivax (2019–2024)"
  ) +
  
  theme_minimal() +
  theme(
    axis.title = element_text(face = "bold"),
    axis.text  = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("output/for mtr/1.7pf pv contribution.jpg",
       height = 8, width = 12)
