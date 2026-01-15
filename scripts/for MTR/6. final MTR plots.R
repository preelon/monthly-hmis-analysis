# this script is prepared to prepare graphs for the MTR based on the 
# suggestions given by the team

rm(list=ls())

options(scipen = 999)

# library
library(tidyverse)
library(scales)

# reading the required data
monthly_hmis_2014_2018 <- read_csv("data/processed/for mtr/2014_2018_monthly_hmis_fin_for_analysis.csv")


# 1. creating a tibble of efy and death for all year
death_dat <- tibble(
  efy = 2012:2017,
  gcyear = factor(c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"), 
                  levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")),
  death_count = c(213, 212, 132, 180, 736,742),
  death_per_100000 = c(0.32, 0.4, 0.25, 0.33,0.99, 0.98)
)

scale_factor_a <- max(death_dat$death_count) / max(death_dat$death_per_100000)
bar_width <- 0.5
# Factor index positions
start_idx <- 1   
end_idx   <- 4   

xmin <- start_idx - bar_width / 2
xmax <- end_idx   + bar_width / 2


ggplot(death_dat, aes(x = gcyear)) +
  
  # Shading for NSP period
  # Shading for previous NSP period
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(death_dat$gcyear) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue1",
    alpha = 0.3
  )+ 
  # Label for the shaded area
  #annotate(
    #"text",
    #x = (xmin + xmax) / 2,
    #y = 600,                   # near top of plot
    #label = "Previous strategic period",
    #color = "grey8",
    #fontface = "bold",
   # size = 5
 ## )+
  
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
    aes(y = death_per_100000 * scale_factor_a, color = "Deaths per 100,000",
        group = 1),
    linewidth = 1.8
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
    size = 4,
    fontface = "bold"
  ) +
  
  scale_x_discrete(breaks = death_dat$gcyear) +
  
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
    subtitle = "shaded area = previous strategic period",
    x = "Year",
    #title = "Malaria Deaths: Absolute Numbers and Mortality Rate"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      # bold and bigger title
    axis.title = element_text(face = "bold", size = 14),       # bigger axis labels
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  ) 

ggsave("output/for mtr/1.fin malaria attributed death.jpg",
       height = 8, width = 10)


# 2. suspect, total and presumed
suspect_total_and_suspect_tested <-
tibble(efy= 2012:2017,
       greg_year = factor(c("2019/20", "2020/21", "2021/22", "2022/23", 
                            "2023/24", "2024/25"),
                          levels = c("2019/20", "2020/21", "2021/22", "2022/23", 
                                     "2023/24", "2024/25")),
       suspect= c(5403951, 4040501, 4040501, 6590417,15421689, 28028106),
       presumed_and_confirmed_cases= c(993999, 1509182, 1220145,1612218, 5444936,10961917),
       confirmed_cases = c(904495, 1408067, 1133515,1534832,5292967,10804524)
)

# Scaling factor for secondary axis
scale_factor_c <- max(suspect_total_and_suspect_tested$suspect) / max(suspect_total_and_suspect_tested$presumed_and_confirmed_cases)

bar_width <- 0.5
end_year <- "2022/23"

ggplot(suspect_total_and_suspect_tested, aes(x = greg_year)) +
  
  # Shading for previous NSP period
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(suspect_total_and_suspect_tested$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue3",
    alpha = 0.3
  )+ 
  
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
  scale_x_discrete(breaks = suspect_total_and_suspect_tested$greg_year) +
  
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
    x = "Years",
    #title = "Trend of suspected, presumed & confirmed, and confirmed malaria cases (2019-2024)",
    subtitle = "shaded area - previous strategic period"
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      # bold and bigger title
    axis.title = element_text(face = "bold", size = 14),       # bigger axis labels
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  ) 


ggsave("output/for mtr/4. fin suspectes, total malaria nad confirmed cases trend.jpg",
       height = 8, width = 10)



# 3. Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia 2019-2024
inpatient_dat <- tibble(
  eth_fiscal_year = 2012:2017,
  greg_year = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"),
  all_inpatients = c(1197317, 889306, 922738, 2132962, 1835505, 2017385),
  malaria_inpatients = c(15307, 20972, 19140, 53882, 102922, 107295)
) |>
  #mutate(factor(greg_year, levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")))|>
  mutate(non_malaria_inpatients = all_inpatients - malaria_inpatients) |>
  mutate(eth_fiscal_year = factor(eth_fiscal_year, levels = 2012:2017),
         mal_pct = malaria_inpatients/all_inpatients*100,
         other_pct = non_malaria_inpatients/all_inpatients*100) |>
  mutate(
    greg_year = factor(greg_year, levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"))
  )|>
  pivot_longer(
    cols = c("mal_pct", "other_pct"),
    names_to = "inpatient_causes_pct",
    values_to = "pct"
  )
inpatient_dat <- inpatient_dat |>
  mutate(
    inpatient_causes_pct = factor(
      inpatient_causes_pct,
      levels = c("other_pct", "mal_pct")  # non-malaria first
    )
  )

# STACKED BAR TRIAL
ggplot(inpatient_dat, aes(
  x = greg_year,
  y = pct,
  fill = inpatient_causes_pct
)) +
  annotate(
    "rect",
    xmin = as.numeric(inpatient_dat$greg_year)[1] - bar_width/2,
    xmax = as.numeric(inpatient_dat$greg_year)[6] + bar_width/2,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue3",
    alpha = 0.3
  )+
  
  geom_col(width = 0.7) +
  
  # Percent labels inside each stack
  geom_text(
    aes(label = paste0(round(pct, 1), "%")),
    position = position_stack(vjust = 0.5),
    size = 4,          # increased from 3
    hjust =0.2,
    color = "white",
    fontface = "bold"
  ) +
  
  # X-axis
  scale_x_discrete(breaks = inpatient_dat$greg_year)+
  
  # Y-axis as percent
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  
  # Fill colors and legend
  scale_fill_manual(
    name = "",
    values = c(
      "other_pct" = "#008B8B",
      "mal_pct" = "#DD8452"
    ),
    labels = c(
      "Non-malaria inpatients",
      "Malaria inpatients"
    )
  ) +
  
  # Labels
  labs(
    subtitle = "shaded area = previous strategic period",
    x = "Years",
    y = "Percentage of inpatient cases",
    #title = "Percentage Contribution of Malaria and Non-Malaria Inpatient cases in Ethiopia (2019–2024)"
  ) +
  
  # Theme with bigger axis text and bold title
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      
    axis.title = element_text(face = "bold", size = 14),      
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  ) +
  
  # Flip coordinates
  coord_flip()

ggsave("output/for mtr/3. fin non-malaria vs malaria inpatient.jpg",
       height = 8, width = 10)


# PF PV contribution stacked bar chart

monthly_hmis_2014_2018 |>
  select(eth_fiscal_year, region, data_type, value) |>
  group_by(eth_fiscal_year, data_type)|>
  summarise(value = sum(value, na.rm = T))|>
  pivot_wider(names_from = data_type,
              values_from = value) |>
  mutate(total_disease_report = pf_conf + pv_conf,
         pv_prop = round(pv_conf/total_disease_report*100,1),
         pf_prop = round(pf_conf/total_disease_report*100,1)) |>
  pivot_longer(cols = c("pf_conf", "pv_conf",  "pm_conf", 
                        "tested", "positives", "mortality", "mixed_conf",
                        "presumed",
                        "pv_prop", "pf_prop"),
               names_to = "data_type",
               values_to = "pct") |>
  filter(data_type %in% c("pf_prop", "pv_prop"))


# constructing a tibble for pf and pv contributions
pf_pv_contribution <- tibble(
  eth_fiscal_year = 2012:2017, 
  greg_year = factor(
    c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"),
    levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")
  ),
  pf_prop = c(82, 80, 78, 74, 65.5, 63.8),
  pv_prop = c(18, 20, 22, 26, 34.5, 36.2)
) |>
  pivot_longer(
    cols = c(pf_prop, pv_prop),
    names_to = "data_type",
    values_to = "pct"
  ) |>
  mutate(
    data_type = factor(
      data_type,
      levels = c("pf_prop", "pv_prop"),
      labels = c("P. falciparum", "P. vivax")
    )
  )

# numeric position of 2022/23 on factor x-axis
shade_end <- which(levels(pf_pv_contribution$greg_year) == "2022/23")

# stacked bar for pf_pv contribution
pf_pv_contribution |>
ggplot(aes(x = greg_year, y = pct, fill = data_type)) +
  
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(pf_pv_contribution$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue1",
    alpha = 0.3
  )+
  
  geom_col(width = 0.7) +
  
  # Percent labels
  geom_text(
    aes(label = paste0(pct, "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 4,
    fontface = "bold"
  ) +
  
  scale_fill_manual(
    name = "",
    values = c(
      "P. falciparum" = "#008B8B",
      "P. vivax" = "#DD8452"
    )
  )+
  
  labs(
    x = "Years",
    y = "Percentage of malaria cases",
    subtitle = "Shaded area indicates previous strategic period"
  ) +
  
  theme_minimal() +
  theme(
    axis.title = element_text(face = "bold", size = 14),
    axis.text  = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size = 12),
    legend.position = "bottom"
  ) +
  coord_flip()


ggsave("output/for mtr/7. fin pf pv contribution.jpg",
       height = 8, width = 10)


# onpatient admission malaria vs non-malaria
#  OPD visit causes
opd_visit <- tibble(eth_fiscal_year = c(2012:2017),
                    greg_year = factor(
                      c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"),
                      levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")
                    ),
                    all_opds = c(61185074, 38200370, 39477966, 43992487, 43210530, 56313788),
                    malaria_opds = c(904495, 1408067,1171339, 1547729, 5677912, 8117982)) |>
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
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(opd_visit$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue1",
    alpha = 0.3
  )+
  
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
    vjust = -0.5,
    size = 5,
    fontface = "bold",
    color = "#008B8B"  
  ) +
  
  # Line: Malaria OPDs
  geom_line(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, color = "Malaria OPDs", group = 1),
    linewidth = 1.3
  ) +
  geom_point(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, color = "Malaria OPDs"),
    size = 2.8
  ) +
  geom_text(
    data = opd_visit |> filter(opd_visit_causes == "malaria_opds"),
    aes(y = count * scale_factor_o, label = scales::comma(count), color = "Malaria OPDs"),
    vjust = -0.5,
    hjust = 0.5,
    size = 5,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_discrete(breaks = opd_visit$greg_year) +
  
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
    subtitle  = "Shaded area = the previous strategic period",
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      # bold and bigger title
    axis.title = element_text(face = "bold", size = 14),       # bigger axis labels
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  )
ggsave("output/for mtr/6. fin malaria vs non malaria opd.jpg",
       height = 8, width = 10)


# Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia 2019-2024
inpatient_dat <- tibble(
  eth_fiscal_year = 2012:2017,
  greg_year = factor(
    c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"),
    levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")
  ),
  all_inpatients = c(1197317, 889306, 922738, 2132962, 1070372, 1284762),
  malaria_inpatients = c(15307, 20972, 19140, 53882, 44657, 124096)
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
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(inpatient_dat$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue1",
    alpha = 0.3
  )+
  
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
    vjust = -0,
    size = 5,
    fontface = "bold"
  ) +
  
  # X-axis breaks
  scale_x_discrete(breaks = inpatient_dat$greg_year) +
  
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
    #title = "Trend of non-malaria Inpatients versus malaria inpatients in Ethiopia 2019-2024",
    subtitle = "shaded area = previous strategic period"
  ) +
  
  # Bold axis titles and numbers
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      # bold and bigger title
    axis.title = element_text(face = "bold", size = 14),       # bigger axis labels
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  )

ggsave("output/for mtr/3. fin non-malaria vs malaria inpatient.jpg",
       height = 8, width = 10)


# death malaria vs non-malaria
#death_malaria_vs_nonmalaria <- tibble(
  #eth_fiscal_year = 2012:2017, 
  #greg_year = factor(
  #  c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"),
   # levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")
  #),
  #all_cause_death = c(41617, 21598, 21697, 50008, 52432, 46079 ),
  #malaria_death = c()


# inpatient malaria CFR 
inpt_cfr <- tibble( eth_fiscal_year = 2012:2017, 
                    greg_year = factor( c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"), levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25") ), 
                    all_mal_admission = c(24400, 20130, 27170, 38847, 88595, 112571), 
                    all_inpt_death = c(215, 175, 203, 286, 691, 700)) |> 
  mutate(cfr = round(all_inpt_death/all_mal_admission*100,2))

# plot inpatient malaria CFR
inpt_cfr |>
  ggplot(aes(x = greg_year, y = cfr, group = 1)) +
  
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(inpt_cfr$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  )+
  
  # line
  geom_line(linewidth = 1.2, color = "cyan4") +
  
  # points
  geom_point(size = 3, color = "cyan4") +
  
  # data labels
  geom_text(
    aes(label = paste0(cfr, "%")),
    vjust = -1,
    hjust = 0,
    size = 4,
    color = "cyan4",
    fontface = "bold"
  ) +
  
  # axes & labels
  scale_y_continuous(
    name = "Case Fatality Rate (%)",
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  labs(
    x = "Year",
    #title = "Inpatient Malaria Case Fatality Rate",
    subtitle = "Shaded area = previous strategic year"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      
    axis.title = element_text(face = "bold", size = 14),       
    axis.text = element_text(face = "bold", size = 12),
    #legend.text = element_text(face = "bold", size =12),
    #legend.position = "bottom"
  )

ggsave("output/for mtr/10. fin inpt malaria cfr.jpg",
       height = 8, width = 10)


# overall malaria CFR 
# Numerator = all mal death (both IPD & OPD)
# Denominator = Conf mal cases (test pos Data element)

overaall_cfr <- tibble( eth_fiscal_year = 2012:2017, 
                    greg_year = factor( c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"), levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")), 
                    all_mal_conf = c(1693121, 1394282, 1774823, 3197129, 5292967, 10804524), 
                    all_mal_death = c(1390, 1595, 895, 2702, 12101, 5523)) |> 
  mutate(cfr = round(all_mal_death/all_mal_conf*100,2))

# plot inpatient malaria CFR
overaall_cfr |>
  ggplot(aes(x = greg_year, y = cfr, group = 1)) +
  
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(inpt_cfr$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  )+
  
  # line
  geom_line(linewidth = 1.2, color = "cyan4") +
  
  # points
  geom_point(size = 3, color = "cyan4") +
  
  # data labels
  geom_text(
    aes(label = paste0(cfr, "%")),
    vjust = -1,
    hjust = 0,
    size = 4,
    color = "cyan4",
    fontface = "bold"
  ) +
  
  # axes & labels
  scale_y_continuous(
    name = "Case Fatality Rate (%)",
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  labs(
    x = "Year",
    #title = "Inpatient Malaria Case Fatality Rate",
    subtitle = "Shaded area = previous strategic year"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      
    axis.title = element_text(face = "bold", size = 14),       
    axis.text = element_text(face = "bold", size = 12),
    #legend.text = element_text(face = "bold", size =12),
    #legend.position = "bottom"
  )


ggsave("output/for mtr/11. fin overall malaria cfr.jpg",
       height = 8, width = 10)


# suspect and positive graph for case management team
suspect_pos <- tibble(eth_fiscal_year = 2012:2017, 
       greg_year = factor( c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25"), 
                           levels = c("2019/20", "2020/21", "2021/22", "2022/23", "2023/24", "2024/25")),
       suspect_cases = c(6995752, 6622124, 7652733,11636008, 15421689, 28028106),
       conf_cases = c(1693121, 1394282, 1774823, 3197129, 5292967, 10804524)) |>
  pivot_longer(
    cols = c(suspect_cases, conf_cases),
    names_to = "case_type",
    values_to = "count"
  ) |>
  mutate(
    case_type = recode(
      case_type,
      suspect_cases = "Suspected cases",
      conf_cases    = "Confirmed cases"
    )
  )


suspect_pos |>
ggplot(aes(x = greg_year, y = count, fill = case_type)) +
  
  # shading up to 2022/23
  geom_rect(
    inherit.aes = FALSE,
    xmin = -Inf,
    xmax = which(levels(suspect_pos$greg_year) == "2022/23") + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "lightblue",
    alpha = 0.3
  )+
  # clustered bars
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  
  # value labels
  geom_text(
    aes(label = scales::comma(count)),
    position = position_dodge(width = 0.8),
    vjust = -0.3,
    size = 3,
    #fontface = "bold"
  ) +
  # manual colors
  scale_fill_manual(
    values = c(
      "Suspected cases" = "cyan4",
      "Confirmed cases" = "orange"
    )
  ) +
  
  # axes & labels
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0.02, 0.1))
  ) +
  labs(
    x = "Year",
    y = "Number of cases",
    fill = NULL,
    title = "Suspected and Confirmed Malaria Cases (2019/20 - 2024/25)",
    subtitle = "Shaded area = previous strategic year"
  ) +
  
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 18),      
    axis.title = element_text(face = "bold", size = 14),       
    axis.text = element_text(face = "bold", size = 12),
    legend.text = element_text(face = "bold", size =12),
    legend.position = "bottom"
  )

ggsave("output/for mtr/12. suspect vs positive.jpg",
       height = 8, width = 10)
