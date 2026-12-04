## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

ddi_acs = read_ipums_ddi("data/input/usa_00049.xml")
acs = read_ipums_micro(ddi_acs)

## ACS recoding --------------------------------------------------------------------------------------------
# defining incarcerated as institutional group quarters
acs = acs %>%
    rename_with(tolower) %>%
    select(year, gq, perwt, sex, age, race, hispan, bpl, citizen, yrimmig) %>%
    haven::zap_labels() %>%
    filter(between(age, 18, 54)) %>%
    mutate(incarc = as.integer(gq == 3))

acs %>% filter(bpl > 56, bpl < 100 | bpl >= 900) %>%            # checking NA birthplaces
  count(bpl, wt = perwt)

## 1. MI's sample definition -------------------------------------------------------------------------------
# men only, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents
# Foreign-born: everyone else, inlcuding people born in US territories (PR, Guam, USVI, Am. Samoa, other)
acs = acs %>%
  mutate(nativity_mi = case_when(
    bpl <= 56          ~ "US-born",       # 50 states + DC
    bpl %in% 100:120   ~ "Foreign-born",  # territories
    citizen == 1       ~ "US-born",       # born abroad to American parents
    TRUE               ~ "Foreign-born"))

rates_mi = acs %>%
  filter(sex == 1) %>%
  group_by(year, nativity_mi) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_mi == "US-born"]) %>%
  ungroup()

print(rates_mi, n = Inf) 

## 2. Corrected territories --------------------------------------------------------------------------------
# men only, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents, or TERRITORIES (PR, Guam, USVI, Am. Samoa, other)
# Foreign-born: everyone else (Census definition)
acs = acs %>%
  mutate(nativity_census = if_else(bpl <= 120 | citizen == 1, "US-born", "Foreign-born"))

rates_census_men = acs %>%
  filter(sex == 1) %>%
  group_by(year, nativity_census) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"]) %>%
  ungroup()

print(rates_census_men, n = Inf)

## 3. Fully corrected: territories + women ------------------------------------------------------------------
# men & women, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents, or TERRITORIES (PR, Guam, USVI, Am. Samoa, other)
# Foreign-born: everyone else (Census definition)
rates_census_all = acs %>%
  group_by(year, nativity_census) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"]) %>%
  ungroup()

print(rates_census_all, n = Inf)

# are immigrant women less likely to be incarcerated? 
acs %>% group_by(sex, nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc), .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(sex) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"])

## Checking odds ratios with all years pooled ---------------------------------------------------------------------------------
acs %>% filter(sex == 1) %>% group_by(nativity_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_mi == "US-born"])

acs %>% filter(sex == 1) %>% group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"])

acs %>% group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"])
