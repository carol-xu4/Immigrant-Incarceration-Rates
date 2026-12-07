## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

# new extract 2008-2024. MI also excludes 2006 & 2007 since insurance variables did not exist then
ddi_acs = read_ipums_ddi("data/input/usa_00052.xml")
acs = read_ipums_micro(ddi_acs)

## ACS recoding --------------------------------------------------------------------------------------------
acs = acs %>%
  rename_with(tolower) %>%
  select(year, serial, perwt, statefip, gq, sex, age, race, hispan, bpl, bpld, citizen, yrimmig,
         relate, marst, incss, incsupp, incwelfr, hinscare, hinscaid, vetstat, classwkrd, occ2010) %>%
  haven::zap_labels() 

## Residual method --------------------------------------------------------------------------------------------
acs = acs %>%
  mutate(immigrant = ifelse(citizen == 2 |
                            citizen == 3, 1, 0)) %>%
  mutate(immig_status = ifelse(bpl < 150 | immigrant == 0 | citizen == 1, 1, NA)) %>%
  mutate(foreign_born = ifelse(bpl >= 150, 1, 0)) %>%
  mutate(immig_status = case_when(
    immigrant == 1 & citizen == 2 ~ 2,
    immigrant == 1 & yrimmig < 1982 ~ 2,
    immigrant == 1 & incss > 0 & incss < 99999 ~ 2,
    immigrant == 1 & incsupp > 0 & incsupp < 99999 ~ 2,
    immigrant == 1 & incwelfr > 0 & incwelfr < 99999 ~ 2,
    immigrant == 1 & hinscare == 2 ~ 2,
    immigrant == 1 & hinscaid == 2 &
      # california — kids May 2016, 19-25 Jan 2020, 50+ May 2022, all ages Jan 2024
      !(statefip == 6 & ((year >= 2016 & age <= 18) | (year >= 2020 & age <= 25) | (year >= 2022 & age >= 50) | year >= 2024)) &
      # dc — Immigrant Children's Program (2000) + DC Healthcare Alliance (adults), all years
      !(statefip == 11) &
      # illinois — All Kids children 2006, HBIS seniors 65+ Dec 2020, HBIA 55-64 Apr 2022 & 42-54 Jul 2022
      !(statefip == 17 & ((year >= 2006 & age <= 18) | (year >= 2020 & age >= 65) | (year >= 2022 & age >= 42))) &
      # washington — Apple Health for Kids 2007, Apple Health Expansion adults 19+ Jul 2024 (capped)
      !(statefip == 53 & ((year >= 2007 & age <= 18) | year >= 2024)) &
      # new york — Child Health Plus children 2014, adults 65+ Jan 2024
      !(statefip == 36 & ((year >= 2014 & age <= 18) | (year >= 2024 & age >= 65))) &
      # oregon — Cover All Kids 2018, Healthier Oregon 19-25/55+ Jul 2022, all ages Jul 2023
      !(statefip == 41 & ((year >= 2018 & age <= 18) | (year == 2022 & (age <= 25 | age >= 55)) | year >= 2023)) &
      # new jersey — Cover All Kids Jan 2023
      !(statefip == 34 & year >= 2023 & age <= 18) &
      # connecticut — HUSKY <=12 Jan 2023, <=15 Jul 2024
      !(statefip == 9  & ((year >= 2023 & age <= 12) | (year >= 2024 & age <= 15))) &
      # rhode island — RIte Care children 2022
      !(statefip == 44 & year >= 2022 & age <= 18) &
      # maine — MaineCare under 21, Jul 2022
      !(statefip == 23 & year >= 2022 & age <= 20) &
      # vermont — children 2022
      !(statefip == 50 & year >= 2022 & age <= 18) &
      # massachusetts — Children's Medical Security Plan 2021
      !(statefip == 25 & year >= 2021 & age <= 18) &
      # utah — CHIP children Jan 2024 (capped)
      !(statefip == 49 & year >= 2024 & age <= 18) ~ 2,
    immigrant == 1 & vetstat == 2 ~ 2,
    immigrant == 1 & classwkrd %in% c(25, 26, 27, 28) ~ 2,
    # occupations requiring licensing/lawful status, per Pew (2018) methodology -----
    immigrant == 1 & occ2010 %in% c(
      2100, 3850, 3060, 3255,                                        # lawyers, police, physicians, RNs
      3000, 3010, 3030, 3040, 3050, 3110, 3120, 3140, 3150,
      3160, 3200, 3210, 3220, 3230, 3245, 3250, 3256, 3258, 3260,
      3310, 3500,                                                     # health care professionals
      2040, 2050, 2060,                                               # religious workers
      2600, 2630, 2700, 2710, 2720, 2740, 2750, 2760,                 # athletes/artists/entertainers
      9800, 9810, 9820, 9830                                          # current military
    ) ~ 2,
    # inferred from Pew's named visa categories (visiting scholars, high-tech workers) --
    immigrant == 1 & occ2010 %in% c(
      2200,                                                           # visiting scholars -> postsecondary teachers
      1005, 1006, 1007, 1010, 1020, 1030, 1050, 1060, 1105, 1106, 1107,  # high-tech: computer occupations
      1320, 1340, 1350, 1360, 1400, 1410, 1420, 1430, 1440, 1450, 1460, 1520, 1530  # high-tech: engineers
    ) ~ 2,
    immigrant == 1 & bpld == 25000 & yrimmig < 2017 ~ 2,
    TRUE ~ immig_status
  )) %>%
  mutate(legal = ifelse(
    immig_status == 1 | immig_status == 2, 1, 0
  )) %>%
  mutate(good = if_else(relate == 2 & immigrant == 1, 1, NA_real_)) %>%
  mutate(legal = ifelse(is.na(legal), 0, legal)) %>%
  group_by(year, serial) %>%
  mutate(slegal = mean(good * legal, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(immig_status = ifelse((slegal > 0 | is.na(slegal)) & immigrant == 1 & relate == 1 & marst == 1,
                               2,
                               immig_status)) %>%
  mutate(good1 = ifelse(relate == 1 & immigrant == 1, 1, NA_real_)) %>%
  group_by(year, serial) %>%
  mutate(hlegal = mean(good1 * legal, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(immig_status =
           ifelse((hlegal > 0 | is.na(hlegal)) &
                    immigrant == 1 & ((relate == 2 & marst == 1) | relate == 3 | relate == 9),
                  2,
                  immig_status
           )) %>%
  mutate(immig_status = ifelse(is.na(immig_status), 3, immig_status)) %>%
  mutate(undercount =
           ifelse(immig_status == 3,
                  1 + (0.13) * (0.925) ^ (year - yrimmig), 0)) %>%
  mutate(perwt = ifelse(undercount > 0, perwt * undercount, perwt)) %>%
  mutate(immig_status = case_when(
    immig_status == 1 ~ "Native-born citizens",
    immig_status == 2 ~ "Legal immigrants",
    immig_status == 3 ~ "Illegal immigrants",
  )) %>%
  mutate(immig_status = factor(immig_status,
                               levels = c("Native-born citizens",
                                          "Legal immigrants",
                                          "Illegal immigrants"))) 

# filter age 18-54 and create incarcerated variable
acs = acs %>%
    filter(age >= 18 & age <= 54) %>%
    mutate(incarc  = as.integer(gq == 3),                 # institutional group quarters
         yrimmig = na_if(yrimmig, 0),                   # 0 = N/A (born in US)
         arr_age = pmax(0, age - (year - yrimmig)))     # age at arrival; negatives recoded to 0

# weighted population by status
acs %>% count(immig_status, wt = perwt)

acs %>%
    group_by(immig_status) %>%
    summarize(pop = sum(perwt))

acs %>% count(immig_status, year, wt = perwt) %>% print(n = Inf)

# write cleaned dataset
acs = acs %>%
    select(-relate, -related, -marst, -incss, -incsupp, -incwelfr,
        -hinscare, -hinscaid, -vetstat, -classwkrd, -occ2010, -immigrant, -legal, -good, -slegal, -good1,
        -hlegal, -undercount, -related)

saveRDS(acs, "data/output/acs_residualmethod.rds")

# puerto ricans????
# MI's main sample: men 18-54, arrived by 15, 2008-2024; immigrants = MI definition (incl. territory-born)
acs %>%
  filter(sex == 1, in_mi_by15, status_mi != "US-born") %>%
  summarise(
    incarcerated_all = sum(perwt * incarc),
    incarcerated_pr  = sum(perwt * incarc * (bpl == 110)),
    pct_pr           = 100 * incarcerated_pr / incarcerated_all
  )
