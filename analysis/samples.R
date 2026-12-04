## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

## Constructed variables in "data-code/acs_cleaning.R":
#   incarc    = 1 if living in institutional group quarters (gq == 3).
#
#   nativity  = "native"    born in the 50 states/DC (bpl <= 99) or born
#                           abroad to American parents (citizen == 1)
#               "territory" born in American Samoa, Guam, Puerto Rico,
#                           USVI, or other U.S. possessions
#                           (bpl 100, 105, 110, 115, 120)
#               "foreign"   everyone else
#
#   yrimmig   = recoded 0 (N/A) to NA
#
#   arr_age   = age - (year - yrimmig), with negative values recoded to 0
#               (as in MI). Uses the survey year not a fixed year (cato 2024 did fixed 2016??)
#
#   mi_sample = TRUE if in MI's main analysis sample: natives born in the
#               states/DC, plus anyone born abroad (foreign-born,
#               territory-born, or born abroad to American parents) who
#               arrived by age 15 (MI footnote 10)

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

## Read in cleaned 2006-2024 ACS ---------------------------------------------------------------------------------------
acs = readRDS("data/output/acs_mi_clean.rds")

# Incarcerated population by nativity and year -----------------------------------------------------------------------
inc_by_year = acs %>%
  filter(incarc == 1, nativity != "native", !is.na(arr_age)) %>%
  mutate(group = case_when(
    nativity == "foreign"   & arr_age <= 15 ~ "Foreign-born, arrived by 15",
    nativity == "foreign"                   ~ "Foreign-born, arrived after 15",
    nativity == "territory" & arr_age <= 15 ~ "Territory-born, arrived by 15",
    TRUE                                    ~ "Territory-born, arrived after 15")) %>%
  count(year, group, wt = perwt)

colors_grp = c(
  "Foreign-born, arrived by 15"      = "#3043B4",
  "Foreign-born, arrived after 15"   = "#3043B4",
  "Territory-born, arrived by 15"    = "#C97703",
  "Territory-born, arrived after 15" = "#C97703")

linetypes_grp = c(
  "Foreign-born, arrived by 15"      = "solid",
  "Foreign-born, arrived after 15"   = "dotted",
  "Territory-born, arrived by 15"    = "solid",
  "Territory-born, arrived after 15" = "dotted")

ggplot(inc_by_year, aes(x = year, y = n, color = group, linetype = group)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_grp) +
  scale_linetype_manual(values = linetypes_grp) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = scales::comma, expand = c(0.02, 0)) +
  labs(
    title = "MPI's 'Foreign-Born' Incarcerated Population",
    subtitle = "Men ages 18–54 in institutional group quarters \nSolid = kept in MI's main sample; dotted = dropped by the arrival-by-15 cutoff",
    x = NULL,
    y = NULL,
    color = NULL,
    linetype = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  guides(color = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2)) +
  theme_minimal() +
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

ggsave("results/incarcerated_n_by_year.png", width = 15, height = 10, device = png)

# Incarceration rates by nativity, CORRECT (census) DEFINITION
rates_census = acs %>%
  mutate(status = if_else(nativity == "foreign", "Foreign-born", "US-born")) %>%  # territories = US-born
  group_by(year, status) %>%
  summarise(rate_100k = 100000 * weighted.mean(incarc, perwt),
            rate_pct  = 100 * weighted.mean(incarc, perwt), .groups = "drop")


rates_census = acs %>%
  mutate(status = if_else(bpl <= 120 | citizen == 1, "US-born", "Foreign-born")) %>%  # states/DC + territories + born abroad to US parents
  group_by(year, status) %>%
  summarise(incarcerated = sum(perwt * incarc),
            population = sum(perwt),
            .groups = "drop") %>%
  mutate(rate_100k = 100000 * incarcerated / population,
         rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_100k / rate_100k[status == "US-born"]) %>%
  ungroup()

print(rates_census, n = Inf)

print(rates_mi, n = Inf)


colors_nat = c("US-born" = "#3043B4", "Foreign-born" = "#C97703")

ggplot(rates_census, aes(x = year, y = rate_100k, color = status)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = scales::comma, limits = c(0, 3000),
                     breaks = seq(0, 3000, by = 1000), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate per 100,000 by Nativity, 2006–2024",
    subtitle = "Men ages 18–54 living in institutional group quarters\nPeople born in US territories counted as US-born (Census definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  theme_cato

ggsave("results/incarc_rate_nativity_census_100k.png", width = 15, height = 10, device = png)

ggplot(rates_census, aes(x = year, y = rate_pct, color = status)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "Share of men ages 18–54 living in institutional group quarters\nPeople born in US territories counted as US-born (Census definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  theme_cato

ggsave("results/incarc_rate_nativity_census_pct.png", width = 15, height = 10, device = png)

## MI Sample replication --------------------------------------------------------------------------------------------
# US born is now only people born in 50states/DC or born abroad to american parents.
# count those born in terriories as foreign born
acs = acs %>%
  mutate(
    nativity_mi = case_when(
      bpl <= 56 ~ "US-born",
      bpl %in% 100:120 ~ "Foreign-born",   # territories lmao
      citizen == 1 ~ "US-born",              # born abroad to American parents
      TRUE ~ "Foreign-born"))

rates_mi = acs %>%
  mutate(status = if_else(nativity_mi == "Foreign-born", "Foreign-born", "US-born")) %>%  
  group_by(year, status) %>%
  summarise(incarcerated = sum(perwt * incarc),
            population = sum(perwt),
            .groups = "drop") %>%
  mutate(rate_100k = 100000 * incarcerated / population,
        rate_pct = 100 * incarcerated / population)


rates_mi = acs %>%
  mutate(status = if_else(nativity_mi == "Foreign-born", "Foreign-born", "US-born")) %>%
  group_by(year, status) %>%
  summarise(incarcerated = sum(perwt * incarc),
            population = sum(perwt),
            .groups = "drop") %>%
  mutate(rate_100k = 100000 * incarcerated / population,
         rate_pct = 100 * incarcerated / population) %>%
  group_by(year) %>%
  mutate(rate_ratio = rate_100k / rate_100k[status == "US-born"]) %>%
  ungroup()

ggplot(rates_mi, aes(x = year, y = rate_100k, color = status)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = scales::comma, limits = c(0, 3000),
                     breaks = seq(0, 3000, by = 1000), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate per 100,000 by Nativity, 2006–2024",
    subtitle = "Men ages 18–54 living in institutional group quarters\nPeople born in US territories counted as foreign-born (MI definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  theme_cato

ggsave("results/MI_incarc_rate_nativity_mi_100k.png", width = 15, height = 10, device = png)

ggplot(rates_mi, aes(x = year, y = rate_pct, color = status)) +
  geom_line(linewidth = 1.8) +
  scale_color_manual(values = colors_nat) +
  scale_x_continuous(breaks = seq(2006, 2024, by = 2), expand = c(0.02, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 3),
                     breaks = seq(0, 3, by = 1), expand = c(0.02, 0)) +
  labs(
    title = "Incarceration Rate by Nativity, 2006–2024",
    subtitle = "Share of men ages 18–54 living in institutional group quarters\nPeople born in US territories counted as foreign-born (MI definition)",
    x = NULL, y = NULL, color = NULL,
    caption = "Source: ACS 2006–2024 via IPUMS") +
  theme_cato

ggsave("results/MI_incarc_rate_nativity_mi_pct.png", width = 15, height = 10, device = png)

table_mi = rates_mi %>%
  select(year, status, incarcerated, population, rate_100k) %>%
  pivot_wider(names_from = status,
              values_from = c(incarcerated, population, rate_100k),
              names_glue = "{status}: {.value}") %>%
  select(year, starts_with("US-born"), starts_with("Foreign-born")) %>%
  mutate(across(-year, ~ scales::comma(.x, accuracy = 1)))

table_mi
write_csv(table_mi, "results/incarc_rate_nativity_mi_table.csv")

# how many people in MI sample vs correct sample?
count_mi = acs %>%
  filter(mi_sample) %>%
  mutate(status = if_else(nativity_mi == "Foreign-born", "Foreign-born", "US-born")) %>%
  group_by(year, status) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop")

print(count_mi, n = Inf)

count_census = acs %>%
  mutate(status = if_else(nativity == "foreign", "Foreign-born", "US-born")) %>%
  group_by(year, status) %>%
  summarise(population   = sum(perwt),
            incarcerated = sum(perwt * incarc),
            .groups = "drop")

print(count_census, n = Inf)

# MI Table 1 - The Effect of Arrival Age on Immigrant/Native Incareration Gaps
summ = function(d, label) {
  d %>%
    summarise(incarcerated = sum(perwt * incarc),
              population   = sum(perwt)) %>%
    mutate(group = label, .before = 1)
}

t1_counts = function(d, sample_label) {
  bind_rows(
    summ(filter(d, nativity_mi != "Foreign-born"),                          "US-born"),
    summ(filter(d, nativity_mi != "Foreign-born", race == 1, hispan == 0),  "US-born non-Hispanic white"),
    summ(filter(d, nativity_mi == "Foreign-born"),                          "Foreign-born")
  ) %>%
    mutate(sample    = sample_label, .before = 1,
           rate_100k = 100000 * incarcerated / population,
           odds      = (incarcerated / population) / (1 - incarcerated / population),
           raw_or_vs_us    = odds / odds[group == "US-born"],
           raw_or_vs_white = odds / odds[group == "US-born non-Hispanic white"]) %>%
    select(-odds)
}

# Arrived by 15
t1_by15 = t1_counts(filter(acs, mi_sample), "Arrived by 15")

# All arrival ages (MI drops foreign-born in the US 1 year or less)
t1_all = t1_counts(
  filter(acs, nativity_mi != "Foreign-born" | (!is.na(yrimmig) & year - yrimmig > 1)),
  "All arrival ages")

t1_check = bind_rows(t1_by15, t1_all)
t1_check
