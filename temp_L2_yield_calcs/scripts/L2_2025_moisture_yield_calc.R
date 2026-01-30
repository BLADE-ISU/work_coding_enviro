#####################################################
# File:     L2_2025_moisture_yield_calc.R
# Author:   Boersma 
# Date:     20-Jan-2026
# Purpose:  Calculate moisture content for L2 samples
#####################################################

# ---- Load Dependencies ----
library(tidyverse)
library(readxl)
library(lubridate)
library(janitor)

# ---- Read-in, Process Data, and Generate CSV's ----

# sorenson
sor_fresh <- read_excel("data/sorenson-fresh-handharvest-eos.xlsx")
sor_dry <- read_excel("data/sorenson-dry-handharvest-eos.xlsx")
sor_trt <- read_excel("data/plot_trt_lists.xlsx", sheet = "sor_trt_list") %>%
    rename(plot = plot_sub_dir)

sor_fresh <- clean_names(sor_fresh)
sor_dry <- clean_names(sor_dry)
sor_trt <- clean_names(sor_trt)

sor_moist <- left_join(sor_fresh, sor_dry, by = c("block", "plot"))
sor_moist <- left_join(sor_moist, sor_trt, by = c("block", "plot"))

sor_moist <- sor_moist %>%
    rename(adj_fresh = adj_sub_sample_frwt) %>%
    mutate(site = "sorenson",
           region = "central",
           mean_dry_bag_gt200 = mean(dry_bag_wt[dry_bag_wt > 200], na.rm = TRUE),
           adj_bag_dry = if_else(
            !is.na(dry_bag_wt) & dry_bag_wt > 200,
            dry_bag_wt,
            mean_dry_bag_gt200,
              ),
            need_dry_bag = if_else(
             is.na(dry_bag_wt) | dry_bag_wt <= 200,
                TRUE, FALSE   
                ),          
            adj_dry = sub_sample_drwt - adj_bag_dry,
            sample_moist = ((adj_fresh - adj_dry)/adj_fresh)) %>%
    select(region, harvest_date, plant_year, plot, leg_n, new_n_trt, age_2025, vt_2025, whole_sample_frwt, sample_moist, need_dry_bag)

write.csv(sor_moist, "data/sorenson-moisture-eos.csv", row.names = FALSE)

sor_yield <- sor_moist %>%
    mutate(dry_whole = (1 - sample_moist) * whole_sample_frwt,
           dry_yield_gm2 = (dry_whole / 3),
           dry_yield_Mgha = dry_yield_gm2 * 0.01,
           dry_yield_tac = dry_yield_Mgha * 0.4461
    ) %>%
    select(region, harvest_date, plot, plant_year, age_2025,
           leg_n, new_n_trt, vt_2025,
           dry_yield_Mgha, dry_yield_tac,
           need_dry_bag)

write.csv(sor_yield, "data/sorenson-yield-eos.csv", row.names = FALSE)
