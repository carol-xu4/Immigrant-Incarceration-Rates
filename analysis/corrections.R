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
    mutate(
        incarc = as.integer(gq == 3),
        yrimmig = na_if(yrimmig, 0),
        arr_age = pmax(0, age - (year - yrimmig)))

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

write_csv(rates_mi,              "results/rates_1_mi.csv")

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

write_csv(rates_census_men,      "results/rates_2_census_men.csv")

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

write_csv(rates_census_all,      "results/rates_3_census_all.csv")

## 4. MI's sample definition, arrived by 15 ---------------------------------------------------------------
# men only, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents
# Foreign-born: everyone else, including people born in US territories (PR, Guam, USVI, Am. Samoa, other)
# Sample: everyone born outside the 50 states/DC must have arrived by age 15
acs = acs %>%
  mutate(in_mi_by15 = bpl <= 56 | (!is.na(arr_age) & arr_age <= 15))

rates_mi_by15 = acs %>%
  filter(sex == 1, in_mi_by15) %>%
  group_by(year, nativity_mi) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_mi == "US-born"]) %>%
  ungroup()

print(rates_mi_by15, n = Inf)

write_csv(rates_mi_by15,         "results/rates_4_mi_by15.csv")

## 5. Corrected territories, arrived by 15 ----------------------------------------------------------------
# men only, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents, or TERRITORIES (PR, Guam, USVI, Am. Samoa, other)
# Foreign-born: everyone else (Census definition)
# Sample: foreign-born must have arrived by age 15; all US-born kept
acs = acs %>%
  mutate(in_census_by15 = nativity_census == "US-born" | (!is.na(arr_age) & arr_age <= 15))

rates_census_men_by15 = acs %>%
  filter(sex == 1, in_census_by15) %>%
  group_by(year, nativity_census) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"]) %>%
  ungroup()

print(rates_census_men_by15, n = Inf)

write_csv(rates_census_men_by15, "results/rates_5_census_men_by15.csv")

## 6. Fully corrected: territories + women, arrived by 15 -------------------------------------------------
# men & women, ages 18-54, ACS 2006-2024 pooled
# US-born: born in the 50 states or DC, or born abroad to American parents, or TERRITORIES (PR, Guam, USVI, Am. Samoa, other)
# Foreign-born: everyone else (Census definition)
# Sample: foreign-born must have arrived by age 15; all US-born kept
rates_census_all_by15 = acs %>%
  filter(in_census_by15) %>%
  group_by(year, nativity_census) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"]) %>%
  ungroup()

write_csv(rates_census_all_by15, "results/rates_6_census_all_by15.csv")

print(rates_census_all_by15, n = Inf)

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

acs %>% filter(sex == 1, in_mi_by15) %>% group_by(nativity_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_mi == "US-born"])

acs %>% filter(sex == 1, in_census_by15) %>% group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"])

acs %>% filter(in_census_by15) %>% group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct = 100 * incarcerated / population,
         rate_ratio = rate_pct / rate_pct[nativity_census == "US-born"])

## PLOTS ------------------------------------------------------------------------------------------------------------------------

theme_cato = theme_minimal() +
  theme(
    plot.title = element_text(size = 30, face = "bold", hjust = 0, color = "black"),
    plot.subtitle = element_text(size = 20, color = "gray40", hjust = 0, margin = margin(b = 10)),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 20),
    legend.key.width = unit(1.5, "cm"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.5),
    panel.grid.minor.y = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_text(size = 25, color = "gray40"),
    axis.text.y = element_text(size = 25, color = "gray40"),
    plot.caption = element_text(size = 12, color = "gray40", hjust = 0),
    plot.caption.position = "plot",
    plot.title.position = "plot",
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA))


## Results tables --------------------------------------------------------------
n_years = n_distinct(acs$year)

pool = function(d, nat_var, label) {
  d %>%
    group_by(nativity = {{ nat_var }}) %>%
    summarise(population = sum(perwt), incarcerated = sum(perwt * incarc), .groups = "drop") %>%
    mutate(definition = label, .before = 1,
           rate_pct = 100 * incarcerated / population,
           rate_ratio = rate_pct / rate_pct[nativity == "US-born"],
           population_avg_yr = population / n_years,
           incarcerated_avg_yr = incarcerated / n_years)
}

# Table 1: pooled 2006–2024, three definitions
table_pooled = bind_rows(
  pool(filter(acs, sex == 1), nativity_mi,     "1. MI: men, territories = foreign-born"),
  pool(filter(acs, sex == 1), nativity_census, "2. Men, territories = US-born"),
  pool(acs,                   nativity_census, "3. Men + women, territories = US-born"))
write_csv(table_pooled, "results/table_pooled_definitions.csv")

# Table 2: rate ratio by year, three definitions
ratio_long = bind_rows(
  rates_mi         %>% filter(nativity_mi == "Foreign-born")     %>% mutate(definition = "MI: men, territories = foreign-born"),
  rates_census_men %>% filter(nativity_census == "Foreign-born") %>% mutate(definition = "Men, territories = US-born"),
  rates_census_all %>% filter(nativity_census == "Foreign-born") %>% mutate(definition = "Men + women, territories = US-born")) %>%
  select(year, definition, rate_ratio)

table_ratio_by_year = ratio_long %>% pivot_wider(names_from = definition, values_from = rate_ratio)
write_csv(table_ratio_by_year, "results/table_rate_ratio_by_year.csv")

# Table 3: territory-born share of MI's foreign-born men
table_territory = acs %>%
  filter(sex == 1, nativity_mi == "Foreign-born") %>%
  mutate(group = if_else(bpl %in% 100:120, "Territory-born", "Other foreign-born")) %>%
  group_by(group) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(pct_of_population   = 100 * population / sum(population),
         pct_of_incarcerated = 100 * incarcerated / sum(incarcerated),
         rate_pct            = 100 * incarcerated / population)
write_csv(table_territory, "results/table_territory_share.csv")

# Table 4: replication of MI Table 1 (raw ORs from t1_check)
table_replication = tribble(
  ~sample,            ~comparison,                   ~mi_regression_or, ~raw_or,
  "Arrived by 15",    "All US-born",                 0.65,              0.67,
  "Arrived by 15",    "US-born non-Hispanic white",  1.25,              1.23,
  "All arrival ages", "All US-born",                 0.44,              0.45,
  "All arrival ages", "US-born non-Hispanic white",  0.82,              0.83)
write_csv(table_replication, "results/table_mi_replication.csv")

## Plot: rate ratio by year ------------------------------------------------------
colors_def = c(
  "MI: men, territories = foreign-born" = "#C97703",
  "Men, territories = US-born"          = "#3043B4",
  "Men + women, territories = US-born"  = "#0D0E51")

ggplot(ratio_long, aes(x = year, y = rate_ratio, color = definition)) +
  geom_hline(yintercept = 1, color = "gray60", linetype = "dashed") +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_def) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, by = 0.25), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant vs. US-Born Incarceration Rate Ratio, 2006–2024",
    subtitle = "Foreign-born incarceration rate ÷ US-born rate, ages 18–54",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  guides(color = guide_legend(nrow = 3)) +
  theme_cato

ggsave("results/rate_ratio_by_definition.png", width = 15, height = 10, device = png)

# actual rate plots
colors_nat = c("US-born" = "#3043B4", "Foreign-born" = "#C97703")

## Rates plot 1: MI definition ---------------------------------------------------
ggplot(rates_mi, aes(x = year, y = rate_pct, color = nativity_mi)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "1. MI definition: men ages 18–54\nPeople born in US territories counted as foreign-born",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  theme_cato

ggsave("results/rates_1_mi.png", width = 15, height = 10, device = png)

## Rates plot 2: territories corrected, men ----------------------------------------
ggplot(rates_census_men, aes(x = year, y = rate_pct, color = nativity_census)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "2. Corrected territories: men ages 18–54\nPeople born in US territories counted as US-born (Census definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  theme_cato

ggsave("results/rates_2_census_men.png", width = 15, height = 10, device = png)

## Rates plot 3: territories corrected, men + women --------------------------------
ggplot(rates_census_all, aes(x = year, y = rate_pct, color = nativity_census)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "3. Fully corrected: men and women ages 18–54\nPeople born in US territories counted as US-born (Census definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  theme_cato

ggsave("results/rates_3_census_all.png", width = 15, height = 10, device = png)

## Rates plot: MI (1) vs. fully corrected (3) --------------------------------------
rates_compare = bind_rows(
  rates_mi         %>% rename(nativity = nativity_mi)     %>% mutate(definition = "MI: men, territories = foreign-born"),
  rates_census_all %>% rename(nativity = nativity_census) %>% mutate(definition = "Corrected: men + women, territories = US-born"))

linetypes_def = c(
  "Corrected: men + women, territories = US-born" = "solid",
  "MI: men, territories = foreign-born"           = "dashed")

ggplot(rates_compare, aes(x = year, y = rate_pct,
                          color = nativity, linetype = definition,
                          group = interaction(nativity, definition))) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_linetype_manual(values = linetypes_def) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "Ages 18–54; solid = corrected definition, dashed = MI definition",
    x = NULL, y = NULL, color = NULL, linetype = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  guides(color = guide_legend(order = 1, nrow = 1),
         linetype = guide_legend(order = 2, nrow = 2,
                                 override.aes = list(color = "gray40"))) +
  theme_cato

ggsave("results/rates_mi_vs_corrected.png", width = 15, height = 10, device = png)

## Rate ratio: MI vs. corrected, with shaded difference -----------------------------
ratio_wide = bind_rows(
  rates_mi         %>% filter(nativity_mi == "Foreign-born")     %>% transmute(year, def = "mi",        rate_ratio),
  rates_census_all %>% filter(nativity_census == "Foreign-born") %>% transmute(year, def = "corrected", rate_ratio)) %>%
  pivot_wider(names_from = def, values_from = rate_ratio)

ggplot(ratio_wide, aes(x = year)) +
  geom_hline(yintercept = 1, color = "gray60", linetype = "dashed") +
  geom_ribbon(aes(ymin = corrected, ymax = mi), fill = "#C97703", alpha = 0.2) +
  geom_line(aes(y = mi,        linetype = "MI: men, territories = foreign-born"), color = "#C97703", linewidth = 1.8) +
  geom_line(aes(y = corrected, linetype = "Corrected: men + women, territories = US-born"), color = "#C97703", linewidth = 1.8) +
  scale_linetype_manual(values = c("Corrected: men + women, territories = US-born" = "solid",
                                   "MI: men, territories = foreign-born"           = "dashed")) +
  annotate("text", x = 2006.2, y = 1.03, label = "Equal rates", hjust = 0, size = 7, color = "gray40") +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1, by = 0.25), expand = c(0.02, 0)) +
  labs(
    title = "Foreign-Born Incarceration Rate as a Share of the US-Born Rate",
    subtitle = "Ages 18–54, all arrival ages; shaded area = difference from MI's definitions",
    x = NULL, y = NULL, linetype = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  guides(linetype = guide_legend(nrow = 2)) +
  theme_cato

ggsave("results/rate_ratio_mi_vs_corrected_shaded.png", width = 15, height = 10, device = png)

## Years in the US ---------------------------------------------------------------
acs = acs %>%
  mutate(yrs_us = pmin(year - yrimmig, 30))   # topcoded at 30+

# rates by single year in the US, foreign-born only
rates_yrs = acs %>%
  filter(nativity_census == "Foreign-born", !is.na(yrs_us)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  group_by(sex_lab, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs, n = Inf)

# US-born reference rates by sex
us_ref = acs %>%
  filter(nativity_census == "US-born") %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  group_by(sex_lab) %>%
  summarise(rate_pct = 100 * sum(perwt * incarc) / sum(perwt))

colors_sex = c("Men" = "#5959e4", "Women" = "#d66792")

ggplot(rates_yrs, aes(x = yrs_us, y = rate_pct, color = sex_lab)) +
  geom_hline(data = us_ref, aes(yintercept = rate_pct, color = sex_lab),
             linetype = "dashed", linewidth = 1, show.legend = FALSE) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_sex) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Incarceration Rate by Years in the US",
    subtitle = "Foreign-born ages 18–54, ACS 2006–2024 pooled; dashed lines = US-born rate\nPeople born in US territories counted as US-born (Census definition)",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS. Incarceration = institutional group quarters.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us.png", width = 15, height = 10, device = png)

## Years in the US, arrived by age 15 ---------------------------------------------------------
rates_yrs_by15 = acs %>%
  filter(nativity_census == "Foreign-born", !is.na(yrs_us), arr_age <= 15) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  group_by(sex_lab, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(rates_yrs_by15, n = Inf)

## Table: 5-year bins --------------------------------------------------------------
table_yrs = acs %>%
  filter(nativity_census == "Foreign-born", !is.na(yrs_us)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women"),
         yrs_bin = cut(yrs_us, breaks = c(-Inf, 4, 9, 14, 19, 24, 29, Inf),
                       labels = c("0–4", "5–9", "10–14", "15–19", "20–24", "25–29", "30+"))) %>%
  bind_rows(mutate(., sex_lab = "Men + women")) %>%
  group_by(yrs_bin, sex_lab) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

print(table_yrs, n = Inf)
write_csv(table_yrs, "results/table_rate_by_years_in_us.csv")

rates_yrs_2024 = acs %>%
  filter(year == 2024, nativity_census == "Foreign-born", !is.na(yrs_us)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  group_by(sex_lab, yrs_us) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop") %>%
  mutate(rate_pct = 100 * incarcerated / population)

us_ref_2024 = acs %>%
  filter(year == 2024, nativity_census == "US-born") %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  group_by(sex_lab) %>%
  summarise(rate_pct = 100 * sum(perwt * incarc) / sum(perwt))

ggplot(rates_yrs_2024, aes(x = yrs_us, y = rate_pct, color = sex_lab)) +
  geom_hline(data = us_ref_2024, aes(yintercept = rate_pct, color = sex_lab),
             linetype = "dashed", linewidth = 1, show.legend = FALSE) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_sex) +
  scale_x_continuous(breaks = seq(0, 30, by = 5),
                     labels = c(seq(0, 25, by = 5), "30+"), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = c(0.02, 0)) +
  labs(
    title = "Immigrant Incarceration Rate by Years in the US, 2024",
    subtitle = "Foreign-born ages 18–54, ACS 2024; dashed lines = US-born rate\nPeople born in US territories counted as US-born (Census definition)",
    x = "Years in the US", y = NULL, color = NULL,
    caption = "Source: ACS 2024 via IPUMS. Incarceration = institutional group quarters.") +
  theme_cato +
  theme(axis.title.x = element_text(size = 20, color = "gray40", margin = margin(t = 10)))

ggsave("results/rate_by_years_in_us_2024.png", width = 15, height = 10, device = png)

## Share of immigrants (ages 18-54) who arrived by age 15 -----------------------------------
# MI definition (territory-born = foreign-born)
acs %>%
  filter(nativity_mi == "Foreign-born", !is.na(arr_age)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  bind_rows(mutate(., sex_lab = "Men + women")) %>%
  group_by(sex_lab) %>%
  summarise(pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

# Census definition (territory-born = US-born)
acs %>%
  filter(nativity_census == "Foreign-born", !is.na(arr_age)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  bind_rows(mutate(., sex_lab = "Men + women")) %>%
  group_by(sex_lab) %>%
  summarise(pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

  ## Share of immigrants (ages 18-54) who arrived by age 15, 2024 only -----------------------
# MI definition (territory-born = foreign-born)
acs %>%
  filter(year == 2024, nativity_mi == "Foreign-born", !is.na(arr_age)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  bind_rows(mutate(., sex_lab = "Men + women")) %>%
  group_by(sex_lab) %>%
  summarise(pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

# Census definition (territory-born = US-born)
acs %>%
  filter(year == 2024, nativity_census == "Foreign-born", !is.na(arr_age)) %>%
  mutate(sex_lab = if_else(sex == 1, "Men", "Women")) %>%
  bind_rows(mutate(., sex_lab = "Men + women")) %>%
  group_by(sex_lab) %>%
  summarise(pct_arrived_by15 = 100 * weighted.mean(arr_age <= 15, perwt))

## US-born men: incarceration rate by age -------------------------------------------------
us_by_age = acs %>%
  filter(sex == 1, nativity_census == "US-born") %>%
  group_by(age) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_pct     = 100 * incarcerated / population,
            .groups = "drop")

print(us_by_age, n = Inf)

# US born with and without black people
## US-born men: all vs. excluding Black vs. non-Hispanic white only
us_rates = acs %>%
  filter(sex == 1, nativity_mi == "US-born") %>%
  mutate(nh_black  = race == 2 & hispan == 0,
         any_black = race == 2,
         nh_white  = race == 1 & hispan == 0)

bind_rows(
  us_rates %>% mutate(group = "1. All US-born men"),
  us_rates %>% filter(!nh_black)  %>% mutate(group = "2. Excluding non-Hispanic Black"),
  us_rates %>% filter(!any_black) %>% mutate(group = "3. Excluding all Black (incl. Hispanic Black)"),
  us_rates %>% filter(nh_white)   %>% mutate(group = "4. Non-Hispanic white only (MI's benchmark)")) %>%
  group_by(group) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            rate_pct     = 100 * incarcerated / population,
            .groups = "drop")

print(us_rates, n = Inf)




## FINAL TABLE --------------------------------------------------------------------------------------------
# MI: men who arrived by 15; territories counted as foreign; 2006-2024 pooled
acs %>%
  filter(sex == 1, in_mi_by15) %>%
  group_by(nativity_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_mi == "US-born"] / (100 - rate_pct[nativity_mi == "US-born"])))

# Men who arrived by 15; territories counted as foreign; 2024
acs %>%
  filter(year == 2024, sex == 1, in_mi_by15) %>%
  group_by(nativity_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_mi == "US-born"] / (100 - rate_pct[nativity_mi == "US-born"])))

# Men and women who arrived by 15; territories counted as foreign; 2024
acs %>%
  filter(year == 2024, in_mi_by15) %>%
  group_by(nativity_mi) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_mi == "US-born"] / (100 - rate_pct[nativity_mi == "US-born"])))

# Men and women who arrived by 15; territories counted as US; 2024
acs %>%
  filter(year == 2024, in_census_by15) %>%
  group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_census == "US-born"] / (100 - rate_pct[nativity_census == "US-born"])))

# Men and women; 5+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024, nativity_census == "US-born" | (year - yrimmig >= 5)) %>%
  group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_census == "US-born"] / (100 - rate_pct[nativity_census == "US-born"])))

# Men and women; 10+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024, nativity_census == "US-born" | (year - yrimmig >= 10)) %>%
  group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_census == "US-born"] / (100 - rate_pct[nativity_census == "US-born"])))

# Men and women; 15+ years residence; territories counted as US; 2024
acs %>%
  filter(year == 2024, nativity_census == "US-born" | (year - yrimmig >= 15)) %>%
  group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_census == "US-born"] / (100 - rate_pct[nativity_census == "US-born"])))

# All immigrants; territories counted as US; 2024
acs %>%
  filter(year == 2024) %>%
  group_by(nativity_census) %>%
  summarise(population = sum(perwt), incarcerated = sum(perwt * incarc)) %>%
  mutate(rate_pct   = 100 * incarcerated / population,
         odds_ratio = (rate_pct / (100 - rate_pct)) / (rate_pct[nativity_census == "US-born"] / (100 - rate_pct[nativity_census == "US-born"])))

