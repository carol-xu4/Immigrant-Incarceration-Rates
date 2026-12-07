## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

acs = readRDS("data/output/acs_residualmethod.rds")

# this extract contains only 2008-2024 since medicaid/medicare variables did not exist before then
# for analyses on illegal immigrants, MI also excludes 2006 & 2007
# MI does not report any counts. Only odds ratios ???
acs = acs %>%
  mutate(
    status_mi = case_when(
      bpl %in% 100:120                       ~ "Legal immigrants",            # MI: territory-born = foreign-born (citizens -> legal)
      immig_status == "Native-born citizens" ~ "US-born",                     # 50 states/DC + born abroad to US parents
      TRUE                                   ~ as.character(immig_status)),
    in_mi_by15 = bpl <= 56 | (!is.na(arr_age) & arr_age <= 15))               # everyone born outside states/DC arrived by 15
  

or_table = function(d) {
  by_status = d %>%
    group_by(group = status_mi) %>%
    summarise(population = sum(perwt), incarcerated = sum(perwt * incarc), .groups = "drop")
  all_imm = d %>%
    filter(status_mi != "US-born") %>%
    summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
    mutate(group = "All immigrants")
  white = d %>%
    filter(status_mi == "US-born", race == 1, hispan == 0) %>%
    summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
    mutate(group = "US-born non-Hispanic white")
  bind_rows(by_status, all_imm, white) %>%
    mutate(rate_pct         = 100 * incarcerated / population,
           odds             = (incarcerated / population) / (1 - incarcerated / population),
           raw_or_vs_us     = odds / odds[group == "US-born"],
           raw_or_vs_white  = odds / odds[group == "US-born non-Hispanic white"],
           rate_ratio_vs_us = rate_pct / rate_pct[group == "US-born"]) %>%
    select(-odds)
}

# MI samples: men 18-54, 2008-2024
mi_by15 = acs %>% filter(sex == 1, in_mi_by15)                                      # arrived by 15
mi_all  = acs %>% filter(sex == 1, status_mi == "US-born" | (year - yrimmig) > 1)   # all arrival ages, drop in US <= 1 yr

or_table(mi_by15)    # MI: unlawful 1.08 vs US-born, 2.13 vs whites; legal 0.52 / 0.98
or_table(mi_all)     # MI: unlawful 0.60 / 1.14; legal 0.34 / 0.64


# 2024 only
mi_by15_2024 = acs %>% filter(year == 2024, sex == 1, in_mi_by15)                                      # arrived by 15
mi_all_2024  = acs %>% filter(year == 2024, sex == 1, status_mi == "US-born" | (year - yrimmig) > 1)   # all arrival ages, drop in US <= 1 yr

or_table(mi_by15_2024)
or_table(mi_all_2024)

## how many people did MI drop from their analyses ---------------------------------------------------------------------------
n_years = n_distinct(acs$year)

funnel = function(d, grp) {
  d %>%
    mutate(step = case_when(
      sex == 2     ~ "Dropped: women",
      !in_mi_by15  ~ "Dropped: arrived after 15",
      TRUE         ~ "Kept in MI sample")) %>%
    group_by(group = {{ grp }}, step) %>%
    summarise(population   = sum(perwt),
              incarcerated = sum(perwt * incarc),
              .groups = "drop") %>%
    group_by(group) %>%
    mutate(pct_population      = 100 * population / sum(population),
           pct_incarcerated    = 100 * incarcerated / sum(incarcerated),
           population_avg_yr   = population / n_years,
           incarcerated_avg_yr = incarcerated / n_years) %>%
    ungroup()
}

# 1. Everyone (ages 18-54)
funnel(acs, "Total")

# 2. US-born vs. foreign-born (MI's definition: territory-born = foreign-born)
# us-born arrived after 15 is those born abroad to american parents. Also dropped by MI
funnel(acs, if_else(status_mi == "US-born", "US-born", "Foreign-born (MI def.)"))

# 3. By legal status (MI's definition)
funnel(acs, status_mi)

dropped = bind_rows(
  funnel(acs, "Total"),
  funnel(acs, if_else(status_mi == "US-born", "US-born", "Foreign-born (MI def.)")),
  funnel(acs, status_mi))
write_csv(dropped, "results/table_mi_dropped.csv")

## territory-born people counted as immgrants by MI
territory_counts = mi_by15 %>%
  filter(status_mi != "US-born") %>%                                     # MI's immigrants
  mutate(territory = case_when(
    bpl == 100 ~ "American Samoa",
    bpl == 105 ~ "Guam",
    bpl == 110 ~ "Puerto Rico",
    bpl == 115 ~ "US Virgin Islands",
    bpl == 120 ~ "Other US possessions",
    TRUE       ~ "Not territory-born")) %>%
  group_by(territory) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct            = 100 * incarcerated / population,
         pct_of_immigrants   = 100 * population / sum(population),
         pct_of_incarcerated = 100 * incarcerated / sum(incarcerated),
         population_avg_yr   = population / n_years,
         incarcerated_avg_yr = incarcerated / n_years) %>%
  arrange(desc(population))

print(territory_counts, n = Inf)

territory_counts %>%
  filter(territory != "Not territory-born") %>%
  summarise(population          = sum(population),
            incarcerated        = sum(incarcerated),
            rate_pct            = 100 * incarcerated / population,
            pct_of_immigrants   = sum(pct_of_immigrants),
            pct_of_incarcerated = sum(pct_of_incarcerated))
