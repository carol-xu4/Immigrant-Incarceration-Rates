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

## Odds ratio by year: MI vs. corrected (arrived by 15) ------------------------------------
summ = function(d, def) {
  d %>%
    group_by(year, nativity) %>%
    summarise(population = sum(perwt), incarcerated = sum(perwt * incarc), .groups = "drop") %>%
    mutate(definition = def)
}

or_by_year = bind_rows(
  # MI: men, territory-born = foreign-born, everyone born outside states/DC arrived by 15
  acs %>% filter(sex == 1, in_mi_by15) %>%
    mutate(nativity = if_else(status_mi == "US-born", "US-born", "Foreign-born")) %>%
    summ("MI: men, territories = foreign-born"),
  # MI vs. whites: same sample, but US-born limited to non-Hispanic whites
  acs %>% filter(sex == 1, in_mi_by15,
                 status_mi != "US-born" | (race == 1 & hispan == 0)) %>%
    mutate(nativity = if_else(status_mi == "US-born", "US-born", "Foreign-born")) %>%
    summ("MI: vs. US-born non-Hispanic white men"),
  # Corrected: men, territory-born = US-born, foreign-born arrived by 15
  acs %>% filter(sex == 1, immig_status == "Native-born citizens" | (!is.na(arr_age) & arr_age <= 15)) %>%
    mutate(nativity = if_else(immig_status == "Native-born citizens", "US-born", "Foreign-born")) %>%
    summ("Corrected: men, territories = US-born"),
  # Corrected: men + women
  acs %>% filter(immig_status == "Native-born citizens" | (!is.na(arr_age) & arr_age <= 15)) %>%
    mutate(nativity = if_else(immig_status == "Native-born citizens", "US-born", "Foreign-born")) %>%
    summ("Corrected: men + women, territories = US-born")) %>%
  mutate(odds = (incarcerated / population) / (1 - incarcerated / population)) %>%
  group_by(definition, year) %>%
  summarise(odds_ratio = odds[nativity == "Foreign-born"] / odds[nativity == "US-born"], .groups = "drop")

write_csv(or_by_year, "results/odds_ratio_by_year_by15.csv")

colors_def = c(
  "MI: vs. US-born non-Hispanic white men"        = "#7C756D",
  "MI: men, territories = foreign-born"           = "#C97703",
  "Corrected: men, territories = US-born"         = "#3043B4",
  "Corrected: men + women, territories = US-born" = "#0D0E51")

linetypes_def = c(
  "MI: vs. US-born non-Hispanic white men"        = "dotted",
  "MI: men, territories = foreign-born"           = "dashed",
  "Corrected: men, territories = US-born"         = "solid",
  "Corrected: men + women, territories = US-born" = "solid")

ggplot(or_by_year, aes(x = year, y = odds_ratio, color = definition, linetype = definition)) +
  geom_hline(yintercept = 1, color = "gray60", linetype = "dashed") +
  geom_hline(yintercept = 0.65, color = "#C97703", linetype = "dotted", linewidth = 1) +
  annotate("text", x = 2020, y = 0.68, label = "MI pooled estimate (0.65)", hjust = 0, size = 7, color = "#C97703") +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_def, breaks = names(colors_def)) +
  scale_linetype_manual(values = linetypes_def, breaks = names(linetypes_def)) +
  scale_x_continuous(breaks = seq(2008, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, by = 0.25), expand = c(0.02, 0)) +
  labs(
    title = "Early-Arriving Immigrant vs. US-Born Incarceration Odds Ratio, 2008–2024",
    subtitle = "Immigrants who arrived by age 15 (MI's main sample), ages 18–54",
    x = NULL, y = NULL, color = NULL, linetype = NULL,
    caption = "Source: ACS 2008–2024 via IPUMS. Incarceration = institutional group quarters. Raw odds ratios, no controls in Cato calculations.") +
  guides(color = guide_legend(nrow = 4), linetype = guide_legend(nrow = 4)) +
  theme_cato

ggsave("results/odds_ratio_by_year_by15.png", width = 15, height = 10, device = png)

acs = acs %>%
  mutate(yrs_us = pmin(year - yrimmig, 30))

## Incarceration by years in the US and legal status, men ----------------------------------
acs = acs %>%
  mutate(yrs_us = pmin(year - yrimmig, 30))   # topcoded at 30+

imm_men = acs %>%
  filter(sex == 1, immig_status != "Native-born citizens", !is.na(yrs_us))   # includes years 0-1 (ICE detention)

rates_yrs_status = bind_rows(
  imm_men %>% mutate(group = "All immigrants"),
  imm_men %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_status, n = Inf)

write_csv(rates_yrs_status, "results/rate_by_years_in_us_status_men.csv")

# US-born reference lines (men)
us_ref = acs %>%
  filter(sex == 1, immig_status == "Native-born citizens") %>%
  summarise(all   = 100 * sum(perwt * incarc) / sum(perwt),
            white = 100 * sum(perwt * incarc * (race == 1 & hispan == 0)) /
                          sum(perwt * (race == 1 & hispan == 0)))

colors_status = c(
  "All immigrants"     = "#0D0E51",
  "Legal immigrants"   = "#7C756D",
  "Illegal immigrants" = "#C97703")

ggplot(rates_yrs_status, aes(x = yrs_us, y = rate_pct, color = group)) +
  geom_hline(yintercept = us_ref$all,   color = "#3043B4", linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = us_ref$white, color = "gray40",  linetype = "dashed", linewidth = 1) +
  annotate("text", x = 30, y = us_ref$all + 0.08,   hjust = 1, size = 7, color = "#3043B4",
           label = paste0("US-born men (", sprintf("%.2f", us_ref$all), "%)")) +
  annotate("text", x = 30, y = us_ref$white + 0.08, hjust = 1, size = 7, color = "gray40",
           label = paste0("US-born non-Hispanic white men (", sprintf("%.2f", us_ref$white), "%)")) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_status, breaks = names(colors_status)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Men's Incarceration Rate by Years in the US",
    subtitle = "Men ages 18–54, ACS 2008–2024 pooled; rates at 0–1 years include ICE detention\nPeople born in US territories counted as US-born",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2008–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_status_men.png", width = 15, height = 10, device = png)

## Incarceration by years in the US and legal status, men, 2021-2024 pooled -----------------
imm_men_2124 = acs %>%
  filter(year %in% 2021:2024, sex == 1, immig_status != "Native-born citizens", !is.na(yrs_us))   # includes years 0-1 (ICE detention)

rates_yrs_status_2124 = bind_rows(
  imm_men_2124 %>% mutate(group = "All immigrants"),
  imm_men_2124 %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_status_2124, n = Inf)
write_csv(rates_yrs_status_2124, "results/rate_by_years_in_us_status_men_2021_2024.csv")

# US-born reference lines (men, 2021-2024)
us_ref_2124 = acs %>%
  filter(year %in% 2021:2024, sex == 1, immig_status == "Native-born citizens") %>%
  summarise(all   = 100 * sum(perwt * incarc) / sum(perwt),
            white = 100 * sum(perwt * incarc * (race == 1 & hispan == 0)) /
                          sum(perwt * (race == 1 & hispan == 0)))

ggplot(rates_yrs_status_2124, aes(x = yrs_us, y = rate_pct, color = group)) +
  geom_hline(yintercept = us_ref_2124$all,   color = "#3043B4", linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = us_ref_2124$white, color = "gray40",  linetype = "dashed", linewidth = 1) +
  annotate("text", x = 30, y = us_ref_2124$all + 0.08,   hjust = 1, size = 7, color = "#3043B4",
           label = paste0("US-born men (", sprintf("%.2f", us_ref_2124$all), "%)")) +
  annotate("text", x = 30, y = us_ref_2124$white + 0.08, hjust = 1, size = 7, color = "gray40",
           label = paste0("US-born non-Hispanic white men (", sprintf("%.2f", us_ref_2124$white), "%)")) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_status, breaks = names(colors_status)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Men's Incarceration Rate by Years in the US, 2021–2024",
    subtitle = "Men ages 18–54, ACS 2021–2024 pooled; rates at 0–1 years include ICE detention\nPeople born in US territories counted as US-born",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2021–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_status_men_2021_2024.png", width = 15, height = 10, device = png)

## Incarceration by years in the US and legal status, men + women, 2021-2024 pooled ----------
imm_all_2124 = acs %>%
  filter(year %in% 2021:2024, immig_status != "Native-born citizens", !is.na(yrs_us))   # includes years 0-1 (ICE detention)

rates_yrs_status_all_2124 = bind_rows(
  imm_all_2124 %>% mutate(group = "All immigrants"),
  imm_all_2124 %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_status_all_2124, n = Inf)
write_csv(rates_yrs_status_all_2124, "results/rate_by_years_in_us_status_all_2021_2024.csv")

# US-born reference lines (men + women, 2021-2024)
us_ref_all_2124 = acs %>%
  filter(year %in% 2021:2024, immig_status == "Native-born citizens") %>%
  summarise(all   = 100 * sum(perwt * incarc) / sum(perwt),
            white = 100 * sum(perwt * incarc * (race == 1 & hispan == 0)) /
                          sum(perwt * (race == 1 & hispan == 0)))

ggplot(rates_yrs_status_all_2124, aes(x = yrs_us, y = rate_pct, color = group)) +
  geom_hline(yintercept = us_ref_all_2124$all,   color = "#3043B4", linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = us_ref_all_2124$white, color = "gray40",  linetype = "dashed", linewidth = 1) +
  annotate("text", x = 30, y = us_ref_all_2124$all + 0.05,   hjust = 1, size = 7, color = "#3043B4",
           label = paste0("US-born (", sprintf("%.2f", us_ref_all_2124$all), "%)")) +
  annotate("text", x = 30, y = us_ref_all_2124$white + 0.05, hjust = 1, size = 7, color = "gray40",
           label = paste0("US-born non-Hispanic white (", sprintf("%.2f", us_ref_all_2124$white), "%)")) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_status, breaks = names(colors_status)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Incarceration Rate by Years in the US, 2021–2024",
    subtitle = "Men and women ages 18–54, ACS 2021–2024 pooled; rates at 0–1 years include ICE detention\nPeople born in US territories counted as US-born",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2021–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_status_all_2021_2024.png", width = 15, height = 10, device = png)

# who is in the 30+ years group -----------------------------------------------------------------
yrs30 = acs %>%
  filter(year %in% 2021:2024, sex == 1, immig_status != "Native-born citizens", yrs_us == 30)

# By chart group (all, legal, illegal)
bind_rows(
  yrs30 %>% mutate(group = "All immigrants"),
  yrs30 %>% mutate(group = as.character(immig_status))) %>%
  group_by(group) %>%
  summarise(records_total        = n(),
            records_incarcerated = sum(incarc),
            population_wt        = sum(perwt),
            incarcerated_wt      = sum(perwt * incarc),
            rate_pct             = 100 * incarcerated_wt / population_wt)

# By citizenship
yrs30 %>%
  mutate(group = case_when(
    citizen == 2                         ~ "Naturalized citizen",
    immig_status == "Legal immigrants"   ~ "Noncitizen, coded legal",
    immig_status == "Illegal immigrants" ~ "Noncitizen, coded illegal")) %>%
  group_by(group) %>%
  summarise(records_total        = n(),
            records_incarcerated = sum(incarc),
            population_wt        = sum(perwt),
            incarcerated_wt      = sum(perwt * incarc),
            rate_pct             = 100 * incarcerated_wt / population_wt)

# 1. Numerator vs. denominator: size, age, arrival year, marital status
ill30 = acs %>%
  filter(year %in% 2021:2024, sex == 1, immig_status == "Illegal immigrants", yrs_us == 30)

ill30 %>%
  group_by(incarcerated = incarc == 1) %>%
  summarise(n_records      = n(),
            population     = sum(perwt),
            mean_age       = weighted.mean(age, perwt),
            median_yrimmig = median(yrimmig),
            pct_married    = 100 * weighted.mean(marst %in% 1:2, perwt))

# 2.among long-term noncitizen men, how often is each group coded illegal?
acs %>%
  filter(year %in% 2021:2024, sex == 1, citizen == 3, yrs_us == 30) %>%
  group_by(incarcerated = incarc == 1) %>%
  summarise(n_records   = n(),
            pct_illegal = 100 * weighted.mean(immig_status == "Illegal immigrants", perwt))

# 3. Arrival years in the illegal 30+ group
ill30 %>%
  mutate(arrival = cut(yrimmig, c(-Inf, 1981, 1985, 1990, Inf),
                       labels = c("Before 1982", "1982-1985", "1986-1990", "1991+"))) %>%
  count(incarcerated = incarc == 1, arrival, wt = perwt)

## Long-term (30+ yrs) immigrant men by citizenship, 2021-2024 ---------------------------------
acs %>%
  filter(year %in% 2021:2024, sex == 1, immig_status != "Native-born citizens", yrs_us == 30) %>%
  mutate(group = case_when(
    citizen == 2                              ~ "Naturalized citizen",
    immig_status == "Legal immigrants"        ~ "Noncitizen, coded legal",
    immig_status == "Illegal immigrants"      ~ "Noncitizen, coded illegal")) %>%
  group_by(group) %>%
  summarise(n_records    = n(),
            population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_pct     = 100 * incarcerated / population)

# avg age of arrival for all immigrants
imm = acs %>%
  filter(immig_status != "Native-born citizens", !is.na(arr_age))

bind_rows(
  imm %>% mutate(group = "All immigrants"),
  imm %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, incarcerated = incarc == 1) %>%
  summarise(records         = n(),
            population_wt   = sum(perwt),
            mean_arr_age    = weighted.mean(arr_age, perwt),
            pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt),
            .groups = "drop")

acs %>%
  filter(immig_status != "Native-born citizens", !is.na(arr_age)) %>%
  group_by(incarcerated = incarc == 1) %>%
  summarise(records          = n(),
            population_wt    = sum(perwt),
            mean_arr_age     = weighted.mean(arr_age, perwt),
            pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

acs %>%
  filter(immig_status != "Native-born citizens", !is.na(arr_age)) %>%
  summarise(records          = n(),
            population_wt    = sum(perwt),
            mean_arr_age     = weighted.mean(arr_age, perwt),
            pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

funnel(acs, status_mi) %>% filter(group == "Illegal immigrants")


## FINAL table: Illegal immigrants only ------------------------------------------------------
# MI sample: men who arrived by 15; territories counted as foreign; 2008-2024 pooled
acs %>%
  filter(sex == 1, in_mi_by15, status_mi %in% c("US-born", "Illegal immigrants")) %>%
  group_by(status_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[status_mi == "US-born"] / (100 - rate_pct[status_mi == "US-born"])))

# Men who arrived by 15; territories counted as foreign; 2024
acs %>%
  filter(year == 2024, sex == 1, in_mi_by15, status_mi %in% c("US-born", "Illegal immigrants")) %>%
  group_by(status_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[status_mi == "US-born"] / (100 - rate_pct[status_mi == "US-born"])))

# Men and women who arrived by 15; territories counted as foreign; 2024
acs %>%
  filter(year == 2024, in_mi_by15, status_mi %in% c("US-born", "Illegal immigrants")) %>%
  group_by(status_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[status_mi == "US-born"] / (100 - rate_pct[status_mi == "US-born"])))

# Men and women who arrived by 15; territories counted as US; 2024
acs %>%
  filter(year == 2024,
         immig_status == "Native-born citizens" |
           (immig_status == "Illegal immigrants" & !is.na(arr_age) & arr_age <= 15)) %>%
  group_by(immig_status) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[immig_status == "Native-born citizens"] / (100 - rate_pct[immig_status == "Native-born citizens"])))

# Men and women; 5+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024,
         immig_status == "Native-born citizens" |
           (immig_status == "Illegal immigrants" & year - yrimmig >= 5)) %>%
  group_by(immig_status) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[immig_status == "Native-born citizens"] / (100 - rate_pct[immig_status == "Native-born citizens"])))

# Men and women; 10+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024,
         immig_status == "Native-born citizens" |
           (immig_status == "Illegal immigrants" & year - yrimmig >= 10)) %>%
  group_by(immig_status) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[immig_status == "Native-born citizens"] / (100 - rate_pct[immig_status == "Native-born citizens"])))

# Men and women; 15+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024,
         immig_status == "Native-born citizens" |
           (immig_status == "Illegal immigrants" & year - yrimmig >= 15)) %>%
  group_by(immig_status) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[immig_status == "Native-born citizens"] / (100 - rate_pct[immig_status == "Native-born citizens"])))

# All illegal immigrants; territories counted as US; 2024
acs %>%
  filter(year == 2024, immig_status %in% c("Native-born citizens", "Illegal immigrants")) %>%
  group_by(immig_status) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[immig_status == "Native-born citizens"] / (100 - rate_pct[immig_status == "Native-born citizens"])))

## % of US-born excluded from MI's native-white comparison ---------------------------------------
acs %>%
  filter(status_mi == "US-born", year == 2024) %>%
  mutate(step = case_when(
    sex == 2                                 ~ "Dropped: women",
    !in_mi_by15                              ~ "Dropped: born abroad to US parents, arrived after 15",
    !(race == 1 & hispan == 0)               ~ "Dropped: men of other races/ethnicities",
    TRUE                                     ~ "Kept: non-Hispanic white men")) %>%
  group_by(step) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc)) %>%
  mutate(pct_population   = 100 * population / sum(population),
         pct_incarcerated = 100 * incarcerated / sum(incarcerated),
         rate_pct         = 100 * incarcerated / population)

acs %>%
  filter(year == 2024, status_mi == "US-born") %>%
  summarise(pct_nh_white_us_men = 100 * weighted.mean(
    status_mi == "US-born" & in_mi_by15 & sex == 1 & race == 1 & hispan == 0, perwt))

acs %>%
  filter(year == 2024, immig_status == "Native-born citizens") %>%
  summarise(pct_nh_white = 100 * weighted.mean(race == 1 & hispan == 0, perwt))

acs %>%
  filter(year == 2024, sex == 1, immig_status == "Native-born citizens") %>%
  summarise(pct_nh_white = 100 * weighted.mean(race == 1 & hispan == 0, perwt),
            pct_excluded = 100 - pct_nh_white)

## Incarceration by years in the US and legal status, men + women, 2021-2024 pooled ----------
imm_all_2124 = acs %>%
  filter(year %in% 2021:2024, immig_status != "Native-born citizens", !is.na(yrs_us))   # includes years 0-1 (ICE detention)

rates_yrs_status_all_2124 = bind_rows(
  imm_all_2124 %>% mutate(group = "All immigrants"),
  imm_all_2124 %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_status_all_2124, n = Inf)
write_csv(rates_yrs_status_all_2124, "results/rate_by_years_in_us_status_all_2021_2024.csv")

# US-born reference lines (men + women, 2021-2024)
us_ref_all_2124 = acs %>%
  filter(year %in% 2021:2024, immig_status == "Native-born citizens") %>%
  summarise(all   = 100 * sum(perwt * incarc) / sum(perwt),
            white = 100 * sum(perwt * incarc * (race == 1 & hispan == 0)) /
                          sum(perwt * (race == 1 & hispan == 0)))

ggplot(rates_yrs_status_all_2124, aes(x = yrs_us, y = rate_pct, color = group)) +
  geom_hline(yintercept = us_ref_all_2124$all,   color = "#3043B4", linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = us_ref_all_2124$white, color = "gray40",  linetype = "dashed", linewidth = 1) +
  annotate("text", x = 30, y = us_ref_all_2124$all + 0.05,   hjust = 1, size = 7, color = "#3043B4",
           label = paste0("US-born (", sprintf("%.2f", us_ref_all_2124$all), "%)")) +
  annotate("text", x = 30, y = us_ref_all_2124$white + 0.05, hjust = 1, size = 7, color = "gray40",
           label = paste0("US-born non-Hispanic white (", sprintf("%.2f", us_ref_all_2124$white), "%)")) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_status, breaks = names(colors_status)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Incarceration Rate by Years in the US, 2021–2024",
    subtitle = "Men and women ages 18–54, ACS 2021–2024 pooled; rates at 0–1 years include ICE detention\nPeople born in US territories counted as US-born",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2021–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_status_all_2021_2024.png", width = 15, height = 10, device = png)



## Years in the US, immigrants who arrived at 16+, men + women, 2021-2024 (people who did NOT arrive as KIDS) ---------------------
imm_adult_2124 = acs %>%
  filter(year %in% 2021:2024, immig_status != "Native-born citizens",
         !is.na(yrs_us), !is.na(arr_age), arr_age >= 16)                  # arrived at 16 or older

rates_yrs_status_adult_2124 = bind_rows(
  imm_adult_2124 %>% mutate(group = "All immigrants"),
  imm_adult_2124 %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_status_adult_2124, n = Inf)
write_csv(rates_yrs_status_adult_2124, "results/rate_by_years_in_us_status_arrived16plus_2021_2024.csv")

ggplot(rates_yrs_status_adult_2124, aes(x = yrs_us, y = rate_pct, color = group)) +
  geom_hline(yintercept = us_ref_all_2124$all,   color = "#3043B4", linetype = "dashed", linewidth = 1) +
  geom_hline(yintercept = us_ref_all_2124$white, color = "gray40",  linetype = "dashed", linewidth = 1) +
  annotate("text", x = 30, y = us_ref_all_2124$all + 0.05,   hjust = 1, size = 7, color = "#3043B4",
           label = paste0("US-born (", sprintf("%.2f", us_ref_all_2124$all), "%)")) +
  annotate("text", x = 30, y = us_ref_all_2124$white + 0.05, hjust = 1, size = 7, color = "gray40",
           label = paste0("US-born non-Hispanic white (", sprintf("%.2f", us_ref_all_2124$white), "%)")) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_status, breaks = names(colors_status)) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Years in the US: Immigrants Who Arrived at 16+, 2021–2024",
    subtitle = "Men and women ages 18–54 who arrived at age 16 or older (excluded from MI's main sample)\nRates at 0–1 years include ICE detention; people born in US territories counted as US-born",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2021–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_status_arrived16plus_2021_2024.png", width = 15, height = 10, device = png)

## incarceration by age, 5+ years of residence for immigrants
age_2124 = acs %>%
  filter(year %in% 2021:2024,
         immig_status == "Native-born citizens" |
           (immig_status != "Native-born citizens" & year - yrimmig >= 5))

rates_age_status = bind_rows(
  age_2124 %>% mutate(group = if_else(immig_status == "Native-born citizens", "US-born", as.character(immig_status))),
  age_2124 %>% filter(immig_status != "Native-born citizens") %>% mutate(group = "All immigrants")) %>%
  group_by(group, age) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_age_status, n = Inf)
write_csv(rates_age_status, "results/rate_by_age_status_5yr_2021_2024.csv")

colors_age = c(
  "US-born"            = "#3043B4",
  "All immigrants"     = "#0D0E51",
  "Legal immigrants"   = "#7C756D",
  "Illegal immigrants" = "#C97703")

linetypes_age = c(
  "US-born"            = "solid",
  "All immigrants"     = "dashed",
  "Legal immigrants"   = "solid",
  "Illegal immigrants" = "solid")

ggplot(rates_age_status, aes(x = age, y = rate_pct, color = group, linetype = group)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_age, breaks = names(colors_age)) +
  scale_linetype_manual(values = linetypes_age, breaks = names(linetypes_age)) +
  scale_x_continuous(breaks = seq(18, 54, by = 6), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Age and Legal Status, 2021–2024",
    subtitle = "Men and women ages 18–54; immigrants with 5+ years in the US, ACS 2021–2024 pooled\nPeople born in US territories counted as US-born",
    x = "Age", y = NULL, color = NULL, linetype = NULL,
    caption = "Source: ACS 2021–2024 via IPUMS. Incarceration = institutional group quarters. Legal status imputed (residual method), with undercount adjustment for illegal immigrants.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_age_status_5yr_2021_2024.png", width = 15, height = 10, device = png)

# what percent of the incarcerated pop is women 2021-2024
acs %>%
  filter(year %in% 2021:2024, incarc == 1) %>%
  group_by(immig_status) %>%
  summarise(pct_women = 100 * weighted.mean(sex == 2, perwt)) %>%
  bind_rows(acs %>% filter(year %in% 2021:2024, incarc == 1) %>%
              summarise(pct_women = 100 * weighted.mean(sex == 2, perwt)) %>%
              mutate(immig_status = "All"))

# what percent of incarcerated immigrants is puerto ricans
# all arrival ages
mi_imm_all = acs %>%
  filter(status_mi != "US-born", !is.na(yrimmig), year - yrimmig > 1)   # MI's immigrants, drop in US <= 1 yr

bind_rows(
  mi_imm_all %>% filter(sex == 1) %>% mutate(sample = "Men (MI's sample)"),
  mi_imm_all %>% mutate(sample = "Men + women")) %>%
  group_by(sample) %>%
  summarise(incarcerated_all = sum(perwt * incarc),
            incarcerated_pr  = sum(perwt * incarc * (bpl == 110)),
            pct_pr           = 100 * incarcerated_pr / incarcerated_all)

# arrived by age 15
mi_imm_by15 = acs %>%
  filter(status_mi != "US-born", in_mi_by15)                            # MI's immigrants who arrived by 15

bind_rows(
  mi_imm_by15 %>% filter(sex == 1) %>% mutate(sample = "Men (MI's sample)"),
  mi_imm_by15 %>% mutate(sample = "Men + women")) %>%
  group_by(sample) %>%
  summarise(incarcerated_all = sum(perwt * incarc),
            incarcerated_pr  = sum(perwt * incarc * (bpl == 110)),
            pct_pr           = 100 * incarcerated_pr / incarcerated_all)

# residual method check
acs %>%
  filter(year == 2024) %>%
  group_by(immig_status) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_100k    = 100000 * incarcerated / population)

acs %>%
  filter(year == 2024) %>%
  group_by(immig_status) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_oct    = incarcerated / population * 100)

# gov workers and licensed occupations
occ_licensed = c(2100, 3850, 3060, 3255, 3000, 3010, 3030, 3040, 3050, 3110, 3120, 3140, 3150,
                 3160, 3200, 3210, 3220, 3230, 3245, 3250, 3256, 3258, 3260, 3310, 3500,
                 2040, 2050, 2060, 2600, 2630, 2700, 2710, 2720, 2740, 2750, 2760,
                 9800, 9810, 9820, 9830)
occ_tech     = c(2200, 1005, 1006, 1007, 1010, 1020, 1030, 1050, 1060, 1105, 1106, 1107,
                 1320, 1340, 1350, 1360, 1400, 1410, 1420, 1430, 1440, 1450, 1460, 1520, 1530)

acs %>%
  filter(year == 2024, citizen == 3) %>%                                   # noncitizens only
  mutate(govt   = classwkrd %in% c(25, 27, 28),                            # govt (not armed forces, which Cato keeps)
         occ    = occ2010 %in% c(occ_licensed, occ_tech),
         either = govt | occ) %>%
  summarise(noncitizens          = sum(perwt),
            govt_workers         = sum(perwt * govt),
            listed_occupations   = sum(perwt * occ),
            either_tell          = sum(perwt * either),
            either_coded_legal   = sum(perwt * either * (immig_status == "Legal immigrants")),
            either_incarcerated  = sum(perwt * either * incarc))

acs %>%
  filter(year == 2024, citizen == 3, occ2010 %in% c(occ_licensed, occ_tech)) %>%
  count(occ2010, wt = perwt, sort = TRUE) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  head(15)

## Incarceration rate by survey year x arrival year x legal status (2008-2024) ----------------
imm = acs %>% filter(immig_status != "Native-born citizens", !is.na(yrimmig))

imm_by_arrival = bind_rows(
  imm %>% mutate(group = "All immigrants"),
  imm %>% mutate(group = as.character(immig_status))) %>%
  group_by(group, year, yrimmig) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

us_by_year = acs %>%
  filter(immig_status == "Native-born citizens") %>%
  group_by(year) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population,
         group = "US-born", yrimmig = NA)

rates_arrival_long = bind_rows(us_by_year, imm_by_arrival)
write_csv(rates_arrival_long, "results/rate_by_year_x_arrival_status_long.csv")

# Wide tables: rows = arrival year (US-born on top), columns = survey year, one table per group
make_wide = function(grp) {
  rates_arrival_long %>%
    filter(group %in% c("US-born", grp)) %>%
    mutate(row = if_else(group == "US-born", "US-born", as.character(yrimmig))) %>%
    select(row, year, rate_pct) %>%
    pivot_wider(names_from = year, values_from = rate_pct) %>%
    arrange(row != "US-born", row)
}

wide_all     = make_wide("All immigrants")
wide_legal   = make_wide("Legal immigrants")
wide_illegal = make_wide("Illegal immigrants")

print(wide_illegal, n = Inf, width = Inf)
print(wide_all, n = Inf, width = Inf)

write_csv(wide_all,     "results/rate_by_year_x_arrival_all.csv")
write_csv(wide_legal,   "results/rate_by_year_x_arrival_legal.csv")
write_csv(wide_illegal, "results/rate_by_year_x_arrival_illegal.csv")

# wghat if we legalized ALL of the non-criminal illegal immigrants???
# 2024 only
acs %>%
  filter(year == 2024) %>%
  mutate(immig_status = as.character(immig_status)) %>%
  bind_rows(acs %>%
              filter(year == 2024, immig_status != "Native-born citizens") %>%
              mutate(immig_status = "All immigrants")) %>%
  group_by(immig_status) %>%
  summarize(pop          = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_pct     = 100 * incarcerated / pop)

acs %>%
  filter(year == 2024, immig_status != "Native-born citizens") %>%
  mutate(status_hypo = if_else(immig_status == "Illegal immigrants" & incarc == 0,
                               "Legal immigrants", as.character(immig_status))) %>%
  pivot_longer(c(immig_status, status_hypo), names_to = "scenario", values_to = "status") %>%
  mutate(status = as.character(status)) %>%
  bind_rows(mutate(., status = "All immigrants")) %>%
  group_by(scenario, status) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_pct     = 100 * incarcerated / population,
            .groups = "drop")
