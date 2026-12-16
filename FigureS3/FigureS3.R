# ==============================================================================
#
# This script evaluates the inter-individual variability (IIV) for K and logit 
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
# IIV values for K and logit are extracted from each model fitting result
#   - IIV values across 10 replicates are plotted in boxplots
#   - IIV values exceeding 1,000 are omitted from the box plots. 
#     Their counts relative to the total number of replicates are displayed 
#     above the corresponding boxes.
#
# R script:
#     - Simulation.R: "1.Simulation/1.Hénin’s model" folder
#     - Sampling.R  : "1.Simulation/1.Hénin’s model" folder
#     - Fit.R       : "2.Fitting" folder
#
# ==============================================================================


library(tidyverse)
library(ggplot2)
library(dplyr)
library(ggh4x)

dat <- read.csv("parameter_eta_size.csv", stringsAsFactors = FALSE)

dat_long <- dat %>%
  select(-flag) %>%       
  mutate(n = factor(n, levels = c(20, 100, 400))) %>%
  pivot_longer(
    cols = -n,
    names_to = "parameter",
    values_to = "value"
  )

eta_size <- ggplot(dat_long, aes(x = n, y = value)) +
  geom_boxplot(aes(group = n), width = 0.5, outlier.shape = NA,
               fill = "gray90", color = "grey40", alpha = 0.5) +
  geom_jitter(width = 0.05, alpha = 0.6, size = 1.8, color = "black") +
  facet_wrap(~ parameter, scales = "free_y") +
  facetted_pos_scales(
    y = list(
      parameter == "eta.K" ~ scale_y_continuous(
        limits = c(0, 500),
        breaks = seq(0, 500, 100)
      ),
      parameter == "eta.logit" ~ scale_y_continuous(
        limits = c(0, 2),
        breaks = seq(0, 2, 0.5)
      )
    )
  ) +
  labs(x = "Sample size (n)", y = "Estimated IIV") +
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
eta_size

ggsave(
  "FigureS3.eps",
  plot = eta_size,
  device = grDevices::cairo_ps,
  width = 15,
  height = 7,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "FigureS3.tif",
  plot = eta_size,
  device = "tiff",
  width = 15,
  height = 7,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "FigureS3.pdf", width = 15, height = 7)
eta_size
dev.off()
