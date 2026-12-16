# ==============================================================================
#
# This script evaluates the relative standard error (RSE%) distribution 
# at different observation duration
# 
# Ten virtual studies, each containing 400 virtual patients over 30 weeks,
# are generated using "Simulation.R".
#
# Datasets with observation durations of 6, 12, 18, and 24 weeks are generated
# by truncating the original 30-week duration using "Sampling_duration.R".
#
# To examine whether extending the observation duration further reduces RSEs,
# additional 10 studies, each comprising 400 patients with 36 weeks
# , are independently simulated using "Simulation.R".
#
# Model fitting is performed for all datasets using "Fit.R".
#
# RSEs of parameter estimates are extracted from each model fitting result
#   - The RSE of the fixed effect was evaluated at a 20% threshold 
#   - RSEs across 10 replicates were plotted in boxplots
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


dat <- read.csv("parameter_RSE_duration.csv", stringsAsFactors = FALSE)

dat_long <- dat %>%
  pivot_longer(-c(nWeek,flag), names_to = "Parameter", values_to = "RSE") %>%
  mutate(nWeek = factor(nWeek, levels = c(6, 12, 18, 24, 30, 36)))

RSE_observation <- ggplot(dat_long, aes(x = nWeek, y = RSE)) +
  geom_boxplot(aes(group = nWeek), width = 0.5, outlier.shape = NA,
               fill = "gray90", color = "grey40", alpha = 0.5) +
  geom_jitter(width = 0.05, alpha = 0.6, size = 1.8, color = "black") +
  geom_hline(yintercept = 20, linetype = "dashed", color = "gray40") +
  annotate("text", x = Inf, y = 20, label = "20%", hjust = 1.1, vjust = -0.5, color = "gray40") +
  facet_wrap(~ Parameter) +
  scale_y_log10(
    breaks = c(0.00001,0.0001,0.001,0.01, 0.1, 1, 10, 100, 1000, 5000),
    labels = c("0.00001","0.0001","0.001","0.01", "0.1", "1", "10", "100", "1000", "5000"),
    minor_breaks = c(seq(1, 10, 1)*0.01, seq(1, 10, 1)*0.1, seq(1, 10, 1),
                     seq(1, 10, 1)*10, seq(1, 10, 1)*100, seq(1, 10, 1)*1000,
                     seq(1, 5, 1)*10000)
  ) +
  labs(x = "Observation duration (Weeks)", y = "RSE (%)") +
  theme_bw() +
  theme(
    legend.position = "right",
    axis.title = element_text(size = 20),
    plot.title = element_text(size = 20, hjust = 0.5),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 20),
    axis.text.x = element_text(size = 20),
    axis.text.y = element_text(size = 20),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 20, r = 30, b = 20, l = 20, unit = "pt"),
    strip.text = element_text(size = 20)
  )
RSE_observation

ggsave(
  "Figure4.eps",
  plot = RSE_observation,
  device = grDevices::cairo_ps,
  width = 16,
  height = 12,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure4.tif",
  plot = RSE_observation,
  device = "tiff",
  width = 16,
  height = 12,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)


pdf(file = "Figure4.pdf", width = 16, height = 10)
RSE_observation
dev.off()

