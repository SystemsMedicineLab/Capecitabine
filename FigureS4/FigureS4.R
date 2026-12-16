# ==============================================================================
#
# This script evaluates the inter-individual variability (IIV) for K and logit 
# at different observation duration
# 
# Ten virtual studies, each containing 400 virtual patients over 30 weeks,
# are generated using "Simulation.R".
#
# Datasets with observation durations of 6, 12, 18, and 24 weeks are generated
# by truncating the original 30-week duration using "Sampling_duration.R".
#
# Additional 10 studies, each comprising 400 patients with 36 weeks
# , are independently simulated using "Simulation.R".
#
# Model fitting is performed for all datasets using "Fit.R".
#
# IIV values for K and logit are extracted from each model fitting result
#   - IIV values across 10 replicates are plotted in boxplots
#   - IIV values exceeding 1,000 are omitted from the box plots. 
#     Their counts relative to the total number of replicates are displayed 
#     above the corresponding boxes.
#
# R script:
#     - Simulation.R         : "1.Simulation/1.Hénin’s model" folder
#     - Sampling_duration.R  : "1.Simulation/1.Hénin’s model" folder
#     - Fit.R                : "2.Fitting" folder
#
# ==============================================================================

library(tidyverse)
library(ggplot2)
library(dplyr)
library(ggh4x)

dat <- read.csv("parameter_eta_duration.csv", stringsAsFactors = FALSE)

dat_long <- dat %>%
  select(-flag) %>%
  mutate(nWeek = factor(nWeek, levels = c(6, 12, 18, 24, 30, 36))) %>%
  pivot_longer(
    cols = -nWeek,
    names_to = "parameter",
    values_to = "value"
  ) %>%
  mutate(
    is_capped = is.na(value) | is.infinite(value) | value > 1000
  )

cap_count <- dat_long %>%
  group_by(nWeek, parameter) %>%
  summarise(
    n_cap = sum(is_capped),
    n_total = n(),
    .groups = "drop"
  ) %>%
  filter(n_cap > 0) %>%
  mutate(
    label = paste0(n_cap, "/", n_total),
    y = 1000
  )

dat_plot <- dat_long %>%
  filter(!is_capped)

eta_duration <- ggplot(dat_plot, aes(x = nWeek, y = value)) +
  geom_boxplot(aes(group = nWeek), width = 0.5, outlier.shape = NA,
               fill = "gray90", color = "grey40", alpha = 0.5) +
  geom_jitter(width = 0.05, alpha = 0.6, size = 1.8, color = "black") +
  # Number of values > 100 or Inf
  geom_text(
    data = cap_count,
    aes(x = nWeek, y = y, label = label),
    inherit.aes = FALSE,
    size = 5,
    color = "black"
  ) +
  facet_wrap(~ parameter, scales = "free_y") +
  facetted_pos_scales(
    y = list(
      parameter == "eta.K" ~ scale_y_continuous(
        limits = c(0, 1000),
        breaks = seq(0, 1000, 200)
      ),
      parameter == "eta.logit" ~ scale_y_continuous(
        limits = c(0, 4),
        breaks = seq(0, 4, 0.5)
      )
    )
  ) +
  labs(
    x = "Observation duration (week)",
    y = "Estimated IIV"
  ) +
  theme_bw() +
  theme(
    legend.position = "right",
    axis.title = element_text(size = 22),
    plot.title = element_text(size = 22, hjust = 0.5),
    legend.title = element_text(size = 22),
    legend.text = element_text(size = 22),
    axis.text.x = element_text(size = 22),
    axis.text.y = element_text(size = 22),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 20, r = 30, b = 20, l = 20, unit = "pt"),
    strip.text = element_text(size = 20)
  )
eta_duration

ggsave(
  "FigureS4.eps",
  plot = eta_duration,
  device = grDevices::cairo_ps,
  width = 15,
  height = 7,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "FigureS4.tif",
  plot = eta_duration,
  device = "tiff",
  width = 15,
  height = 7,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "FigureS4.pdf", width = 15, height = 7)
eta_duration
dev.off()

