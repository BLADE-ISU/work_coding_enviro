#####################################################
# File:     L2_2025_yield_viz.R
# Author:   Boersma
# Date:     20-Jan-2026
# Purpose:  Visualize 2025 L2 yield data
#####################################################

# ---- Load Dependencies ----
library(tidyverse)

# ---- Read-in RDS and Raw Data As-needed ----
summaries <- readRDS("R_objects/sor_summaries.rds")

# ---- Visualize 2025 L2 Yield Data ----
stopifnot(is.list(summaries))

fig_dir  <- "figures"
fig_date <- format(Sys.Date(), "%Y%m%d")

L2_plot_title   <- "LAMPS 2.0 (L2) Biomass: Growing Season 2025"
L2_plot_caption <- "Error bars indicate 95% confidence interval."

# Larger, legible theme
L2_theme <- theme_bw(base_size = 16) +
  theme(
    plot.title   = element_text(size = 18, face = "bold"),
    axis.title   = element_text(size = 16),
    axis.text    = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text  = element_text(size = 13),
    strip.text   = element_text(size = 14),
    plot.caption = element_text(size = 12, hjust = 0),
    plot.margin  = margin(10, 10, 16, 10)
  )

# Helper: count levels (base R)
n_levels <- function(x) length(unique(x[!is.na(x)]))

# ==========================================================
# ---- MAIN EFFECT FIGURES (a, ln, l2n, t) ----
# ==========================================================

# ---- a ----
df_plot <- summaries[["a"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

p_a <- ggplot(df_plot, aes(x = factor(age_2025), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 4) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.05))) +
  labs(
    x = "Stand age (years)",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("a_", fig_date, ".png")),
  plot = p_a, width = 7, height = 6, dpi = 300
)

# ---- ln ----
df_plot <- summaries[["ln"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

p_ln <- ggplot(df_plot, aes(x = factor(leg_n), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 4) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.05))) +
  labs(
    x = "Legacy N (kg N ha⁻¹)",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("ln_", fig_date, ".png")),
  plot = p_ln, width = 7, height = 6, dpi = 300
)

# ---- l2n ----
df_plot <- summaries[["l2n"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

p_l2n <- ggplot(df_plot, aes(x = factor(new_n_trt), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 4) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.05))) +
  labs(
    x = "L2 N treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("l2n_", fig_date, ".png")),
  plot = p_l2n, width = 7, height = 6, dpi = 300
)

# ---- t ----
df_plot <- summaries[["t"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

p_t <- ggplot(df_plot, aes(x = factor(vt_2025), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 4) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.05))) +
  labs(
    x = "VT treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("t_", fig_date, ".png")),
  plot = p_t, width = 7, height = 6, dpi = 300
)

# ==========================================================
# ---- TWO-WAY FIGURES (facet by factor with fewest levels) ----
# Codes: a_ln, a_l2n, a_t, ln_l2n, ln_t, l2n_t
# ==========================================================

# ---- a_ln ----
df_plot <- summaries[["a_ln"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

# Choose facet var as the one with fewer levels
lvl_age <- n_levels(df_plot$age_2025)
lvl_ln  <- n_levels(df_plot$leg_n)
facet_var <- if (lvl_age <= lvl_ln) "age_2025" else "leg_n"
x_var     <- if (facet_var == "age_2025") "leg_n" else "age_2025"

p_a_ln <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "age_2025") "Stand age (years)" else "Legacy N (kg N ha⁻¹)",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("a_ln_", fig_date, ".png")),
  plot = p_a_ln, width = 10, height = 6, dpi = 300
)

# ---- a_l2n ----
df_plot <- summaries[["a_l2n"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

lvl_age <- n_levels(df_plot$age_2025)
lvl_l2n <- n_levels(df_plot$new_n_trt)
facet_var <- if (lvl_age <= lvl_l2n) "age_2025" else "new_n_trt"
x_var     <- if (facet_var == "age_2025") "new_n_trt" else "age_2025"

p_a_l2n <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "age_2025") "Stand age (years)" else "L2 N treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("a_l2n_", fig_date, ".png")),
  plot = p_a_l2n, width = 10, height = 6, dpi = 300
)

# ---- a_t ----
df_plot <- summaries[["a_t"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

lvl_age <- n_levels(df_plot$age_2025)
lvl_t   <- n_levels(df_plot$vt_2025)
facet_var <- if (lvl_age <= lvl_t) "age_2025" else "vt_2025"
x_var     <- if (facet_var == "age_2025") "vt_2025" else "age_2025"

p_a_t <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "age_2025") "Stand age (years)" else "VT treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("a_t_", fig_date, ".png")),
  plot = p_a_t, width = 10, height = 6, dpi = 300
)

# ---- ln_l2n ----
df_plot <- summaries[["ln_l2n"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

lvl_ln  <- n_levels(df_plot$leg_n)
lvl_l2n <- n_levels(df_plot$new_n_trt)
facet_var <- if (lvl_ln <= lvl_l2n) "leg_n" else "new_n_trt"
x_var     <- if (facet_var == "leg_n") "new_n_trt" else "leg_n"

p_ln_l2n <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "leg_n") "Legacy N (kg N ha⁻¹)" else "L2 N treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("ln_l2n_", fig_date, ".png")),
  plot = p_ln_l2n, width = 10, height = 6, dpi = 300
)

# ---- ln_t ----
df_plot <- summaries[["ln_t"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

lvl_ln <- n_levels(df_plot$leg_n)
lvl_t  <- n_levels(df_plot$vt_2025)
facet_var <- if (lvl_ln <= lvl_t) "leg_n" else "vt_2025"
x_var     <- if (facet_var == "leg_n") "vt_2025" else "leg_n"

p_ln_t <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "leg_n") "Legacy N (kg N ha⁻¹)" else "VT treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("ln_t_", fig_date, ".png")),
  plot = p_ln_t, width = 10, height = 6, dpi = 300
)

# ---- l2n_t ----
df_plot <- summaries[["l2n_t"]]
y_nlab  <- min(df_plot$ci95_low, na.rm = TRUE) - 5

lvl_l2n <- n_levels(df_plot$new_n_trt)
lvl_t   <- n_levels(df_plot$vt_2025)
facet_var <- if (lvl_l2n <= lvl_t) "new_n_trt" else "vt_2025"
x_var     <- if (facet_var == "new_n_trt") "vt_2025" else "new_n_trt"

p_l2n_t <- ggplot(df_plot, aes(x = factor(.data[[x_var]]), y = mean)) +
  geom_col(width = 0.7, fill = "grey70") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.25) +
  geom_text(aes(label = paste0("n = ", n)), y = y_nlab, size = 3.8) +
  facet_wrap(stats::as.formula(paste("~", facet_var))) +
  coord_cartesian(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0.20, 0.05))) +
  labs(
    x = if (x_var == "vt_2025") "VT treatment" else "L2 N treatment",
    y = "Dry yield (Mg ha⁻¹)",
    title = L2_plot_title,
    caption = L2_plot_caption
  ) +
  L2_theme

ggsave(
  filename = file.path(fig_dir, paste0("l2n_t_", fig_date, ".png")),
  plot = p_l2n_t, width = 10, height = 6, dpi = 300
)