#########################################################
# File:     L2_2025_summary_sets.R
# Author:   Boersma
# Date:     20-Jan-2026
# Purpose:  Create summary datasets for 2025 L2 analyses
#########################################################

# ---- Load Dependencies ----
library(tidyverse)

source("scripts/L2_2025_helper_functions.R")

# ---- Read-in Data ----
sor_yield <- read_csv("data/sorenson-yield-eos.csv")

# ---- Generate Summary Datasets ----
summaries <- make_trt_summaries(
  df = sor_yield,            # <-- your yield dataframe
  response_var = "dry_yield_Mgha"
)

# -- Inspect summaries

# summary characteristics
class(summaries)
length(summaries)
names(summaries)

object.size(summaries)

# summary previews
summaries[["a"]]
summaries[["a_ln_t"]]
summaries[["t"]]
summaries[["ln_l2n"]]
summaries[["ln_l2n_t"]]

# ---- Save Summary Datasets ----
saveRDS(
  summaries,
  file = "R_objects/sor_summaries.rds"
)
