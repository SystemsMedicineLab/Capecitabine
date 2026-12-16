# ==============================================================================
#
# This script aims to assess the time profiles for probability of 
# AEs under corrected model.
# 
# To assess the model correction, K is reduced to 25% of its nominal value 
# to represent a slow metaboliser (Offer et al, 2014).
#   Offer, et al (2014). Comparative functional analysis of dpyd variants of 
#   potential clinical relevance to dihydropyrimidine dehydrogenase activity. 
#   Cancer Res. 74, 2545-2554. DOI: 10.1158/0008-5472.can-13-2482.
#
# Two scenarios are simulated using "Simulation.R" for 30 weeks. All other 
# parameters were fixed at their nominal values.
#     - A. K=0.102  /week, dose = 2500 mg BID. 
#     - B. K=0.0255 /week, dose = 2500 mg BID. 
#
# R script:
#     - Simulation.R: "1.Simulation/1.Corrected model" folder
#
# ==============================================================================

rm(list=ls())
library(tidyr)
library(ggplot2)
library(dplyr)
library(patchwork)

#===============================================================================
# 1. P v TIME   -   K = 0.102/week
#===============================================================================
obs_K         <- read.csv("K.csv",stringsAsFactors = F)
obs_K$week    <- as.numeric(obs_K$week)
obs_plot_K    <- obs_K[c("ID", "week", "score")]

obs_plot_K    <- obs_plot_K %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_K     <- obs_plot_K %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_K      <- ggplot() +
  geom_col(data = obs_sum_K,aes(x = week, y = Prop, fill = Grade),
           position = "fill",width = 0.9,color = "white",
           linewidth = 0.2,alpha = 0.95) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 20),
    legend.position = "none",
    axis.title = element_text(size = 18),
    plot.title = element_text(size = 18, hjust = 0.5),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
P_time_K


#===============================================================================
# 2. P v TIME (g/week)  -  K = 0.0255/week
#===============================================================================
obs_025K         <- read.csv("0.25K.csv",stringsAsFactors = F)
obs_025K$week    <- as.numeric(obs_025K$week)
obs_plot_025K     <- obs_025K[c("ID", "week", "score")]

obs_plot_025K     <- obs_plot_025K %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_025K      <- obs_plot_025K %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_025K       <- ggplot() +
  geom_col(data = obs_sum_025K,aes(x = week, y = Prop, fill = Grade),
           position = "fill",width = 0.9,color = "white",
           linewidth = 0.2,alpha = 0.95) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 20),
    legend.position = "none",
    axis.title = element_text(size = 18),
    plot.title = element_text(size = 18, hjust = 0.5),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
P_time_025K




#===============================================================================
# 5. Combine all 4 figures
#===============================================================================

combined_plot <- (
    (P_time_K | P_time_025K)
) +
  plot_annotation(
    tag_levels = "A"
  )
combined_plot

ggsave(
  "Figure2.eps",
  plot = combined_plot,
  device = grDevices::cairo_ps,
  width = 16,
  height = 6,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure2.tif",
  plot = combined_plot,
  device = "tiff",
  width = 16,
  height = 6,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "Figure2.pdf", width = 16, height = 6)
combined_plot
dev.off()






