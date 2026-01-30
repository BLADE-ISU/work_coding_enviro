#########################################################
# File:     L2_2025_helper_functions.R
# Author:   Boersma
# Date:     20-Jan-2026
# Purpose:  Functions to loop through L2 trt combos
#########################################################

# ---- Load Dependencies ----
library(tidyverse)

# ---- Define helper variables and codes as-needed ----
# Letter codes for treatment variables (edit here if names change later)
L2_trt_codes <- c(
  age_2025  = "a",
  leg_n     = "ln",
  new_n_trt = "l2n",
  vt_2025   = "t"
)

# ---- L2 Treatment Summary Generator Function ----
make_trt_summaries <- function(
  df,
  trt_vars = c("age_2025", "leg_n", "new_n_trt", "vt_2025"),
  trt_codes = L2_trt_codes,
  response_var = "yield_Mgha",
  conf_level = 0.95,
  drop_na_group_rows = TRUE,
  save_rds_path = NULL
) {

  # -- checks
  if (!is.data.frame(df)) {
    stop("df must be a data.frame (or tibble).")
  }

  if (!all(trt_vars %in% names(trt_codes))) {
    stop("All trt_vars must have a matching code in trt_codes.")
  }

  missing_trt <- setdiff(trt_vars, names(df))
  if (length(missing_trt) > 0) {
    stop("Missing treatment variables in df: ", paste(missing_trt, collapse = ", "))
  }

  if (!response_var %in% names(df)) {
    stop("Response variable not found in df: ", response_var)
  }

  # -- helper: summarize one combination
  summarize_combo <- function(group_vars) {

    # - filter out NA groups (optional)
    dat <- df
    if (drop_na_group_rows) {
      dat <- dat |>
        dplyr::filter(
          dplyr::if_all(dplyr::all_of(group_vars), ~ !is.na(.x))
        )
    }

    # - CI settings
    alpha <- 1 - conf_level
    p <- 1 - alpha / 2

    # - compute summary stats
    dat |>
      dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) |>
      dplyr::summarise(
        n = sum(!is.na(.data[[response_var]])),
        mean = mean(.data[[response_var]], na.rm = TRUE),
        sd = stats::sd(.data[[response_var]], na.rm = TRUE),
        se = {
          n_ <- sum(!is.na(.data[[response_var]]))
          s_ <- stats::sd(.data[[response_var]], na.rm = TRUE)
          if (is.na(s_) || n_ < 2) NA_real_ else s_ / sqrt(n_)
        },
        ci95_low = {
          n_ <- sum(!is.na(.data[[response_var]]))
          m_ <- mean(.data[[response_var]], na.rm = TRUE)
          s_ <- stats::sd(.data[[response_var]], na.rm = TRUE)

          if (is.na(s_) || n_ < 2) {
            NA_real_
          } else {
            se_ <- s_ / sqrt(n_)
            tcrit_ <- stats::qt(p, df = n_ - 1)
            m_ - tcrit_ * se_
          }
        },
        ci95_high = {
          n_ <- sum(!is.na(.data[[response_var]]))
          m_ <- mean(.data[[response_var]], na.rm = TRUE)
          s_ <- stats::sd(.data[[response_var]], na.rm = TRUE)

          if (is.na(s_) || n_ < 2) {
            NA_real_
          } else {
            se_ <- s_ / sqrt(n_)
            tcrit_ <- stats::qt(p, df = n_ - 1)
            m_ + tcrit_ * se_
          }
        },
        .groups = "drop"
      )
  }

  # -- generate all non-empty combinations of treatment vars
  trt_combos <- unlist(
    lapply(seq_along(trt_vars), function(k) combn(trt_vars, k, simplify = FALSE)),
    recursive = FALSE
  )

  # -- build named list using letter codes (e.g., a_ln_l2n)
  summaries <- setNames(
    lapply(trt_combos, summarize_combo),
    vapply(
      trt_combos,
      function(v) paste(trt_codes[v], collapse = "_"),
      character(1)
    )
  )

  # -- attach metadata
  attr(summaries, "response_var") <- response_var
  attr(summaries, "trt_vars") <- trt_vars
  attr(summaries, "trt_codes") <- trt_codes
  attr(summaries, "conf_level") <- conf_level

  # -- optional save to disk
  if (!is.null(save_rds_path)) {
    saveRDS(summaries, file = save_rds_path)
  }

  summaries
}