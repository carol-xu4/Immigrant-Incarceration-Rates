## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

## Read 2006-2024 ACS sample
ddi_acs = read_ipums_ddi("data/input/usa_00048.xml")
acs = read_ipums_micro(ddi_acs)

acs = acs %>%
  rename_with(tolower) %>%
  select(year, gq, perwt, sex, age, race, hispan, bpl, citizen, yrimmig) %>%
  mutate(bpl_lab = as.character(as_factor(bpl))) %>%   
  haven::zap_labels() %>%
  filter(sex == 1, between(age, 18, 54)) %>%
  mutate(
    incarc = as.integer(gq == 3),

    territory = bpl %in% c(100, 105, 110, 115, 120),   # Am. Samoa, Guam, PR, USVI, other
    nativity = case_when(
      territory                  ~ "territory",
      bpl <= 99 | citizen == 1   ~ "native",           # 50 states/DC + born abroad to US parents
      TRUE                       ~ "foreign"
    ),
    fb_mi = nativity != "native",                       # MI definition of foreign-born
    fb_census = nativity == "foreign",                  # Census definition

    yrimmig = na_if(yrimmig, 0),
    yrs_us  = year - yrimmig,
    arr_age = pmax(0, age - yrs_us),                    # negatives recoded to 0, like MI
    recent_arrival = !is.na(yrs_us) & yrs_us <= 1,      # MI drops these in later-arrival analyses

    # native race/ethnicity for the white benchmark
    race_eth = case_when(
      hispan != 0      ~ "Hispanic",
      race == 1        ~ "White",
      race == 2        ~ "Black",
      race == 3        ~ "Native American",
      race %in% 4:6    ~ "Asian/PI",
      TRUE             ~ "Other"),

    # MI main-sample flag: natives born in states/DC, plus anyone born abroad who arrived by 15
    mi_sample = (nativity == "native" & is.na(arr_age)) | (!is.na(arr_age) & arr_age <= 15))

# quick checks before saving
acs %>% count(nativity, wt = perwt)
acs %>% filter(fb_mi, is.na(yrimmig)) %>% nrow()       
acs %>% count(year)                                  

saveRDS(acs, "data/output/acs_mi_clean.rds")
