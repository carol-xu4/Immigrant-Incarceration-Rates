## Preliminaries
if (!require("pacman")) install.packages("pacman")
pacman::p_load(matrixStats, tidyverse, ggthemes, readxl, data.table, gdata, ipumsr)

setwd("C:/Users/CarolXu/OneDrive - Cato Institute/Desktop/MI incarceration rates")

acs = readRDS("data/output/acs_residualmethod.rds")

# this extract contains only 2008-2024 since medicaid/medicare variables did not exist before then
# for analyses on illegal immigrants, MI also excludes 2006 & 2007

