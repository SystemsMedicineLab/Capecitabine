# ==============================================================================
#
# This script evaluates the relative standard error (RSE%) distribution 
# at different sample size.
# 
# Ten virtual studies, each containing 400 virtual patients,
# are generated using "Simulation.R".
#
# Sample sizes of 100 and 20 are obtained by randomly sampling 
# patients from each simulated study using "Sampling.R".
#
# Model fitting is performed for all datasets using "Fit.R".
#
# In this script, RSEs of parameter estimates are extracted from 
# each model fitting result.
#   - The RSE of the fixed effect was evaluated at a 20% threshold 
#   - RSEs across 10 replicates were plotted in boxplots
#
# R script:
#     - Simulation.R: "1.Simulation/1.Hénin’s model" folder
#     - Sampling.R  : "1.Simulation/1.Hénin’s model" folder
#     - Fit.R       : "2.Fitting" folder
#
# ==============================================================================


rm(list=ls())
library(tidyverse)
library(ggplot2)
library(dplyr)


dat <- read.csv("parameter_RSE_Q.csv", stringsAsFactors = FALSE)

dat_long <- dat %>%
  select(-flag) %>%       
  mutate(n = factor(n, levels = c(20, 100, 400))) %>%
  pivot_longer(
    cols = -n,
    names_to = "parameter",
    values_to = "value"
  )

RSE_sample <- ggplot(dat_long, aes(x = n, y = value)) +
  geom_boxplot(aes(group = n), width = 0.5, outlier.shape = NA,
               fill = "gray90", color = "grey40", alpha = 0.5) +
  geom_jitter(width = 0.05, alpha = 0.6, size = 1.8, color = "black") +
  geom_hline(yintercept = 20, linetype = "dashed", color = "gray40") +
  annotate("text", x = Inf, y = 20, label = "20%", hjust = 1.1, vjust = -0.5, color = "gray40") +
  facet_wrap(~ parameter) +
  labs(x = "Sample size (n)", y = "RSE (%)") +
  scale_y_log10(
    limits = c(0.01, 60000),
    breaks = c(0.01, 0.1, 1, 10, 100, 1000, 10000, 60000),
    labels = c("0.01", "0.1", "1", "10", "100", "1000", "10000", "60000"),
    minor_breaks = c(seq(1, 10, 1)*0.01, seq(1, 10, 1)*0.1, seq(1, 10, 1), 
                     seq(1, 10, 1)*10, seq(1, 10, 1)*100, seq(1, 10, 1)*1000, 
                     seq(1, 5, 1)*60000)
  ) +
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
RSE_sample

ggsave(
  "Figure2.eps",
  plot = RSE_sample,
  device = grDevices::cairo_ps,
  width = 16,
  height = 12,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure2.tif",
  plot = RSE_sample,
  device = "tiff",
  width = 16,
  height = 12,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)


pdf(file = "Figure2.pdf", width = 16, height = 12)
RSE_sample
dev.off()
