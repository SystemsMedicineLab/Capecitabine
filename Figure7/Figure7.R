# ==============================================================================
#
# This script aims to explore the model application on 
# DPYD variant-guided dose reduction. 
# 
# Two treatment strategies are simulated using 
# "Simulation.R" for 30 weeks. All other parameters were fixed at their 
# nominal values.
#     - A. 14-day on 7-day off, dose = 1000 mg/m2. 
#     - B. 7-day on 7-day off, fixed dose = 1500 mg. 
#
# The time profiles of the probability of grade 2 HFS are compared. 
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
# 1. P v TIME   -   K = 0.102*0.7/week 75% dose
#===============================================================================
obs_14_7         <- read.csv("14on7off_1000.csv",stringsAsFactors = F)
obs_14_7$week    <- as.numeric(obs_14_7$week)
obs_plot_14_7    <- obs_14_7[c("ID", "week", "score")]

obs_plot_14_7    <- obs_plot_14_7 %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_14_7     <- obs_plot_14_7 %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_14_7      <- ggplot() +
  geom_col(data = obs_sum_14_7,aes(x = week, y = Prop, fill = Grade),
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
P_time_14_7


#===============================================================================
# 2. P v TIME (g/week)  -  K = 0.102*0.5/week  50% dose
#===============================================================================
obs_77         <- read.csv("7on7off_1500.csv",stringsAsFactors = F)
obs_77$week    <- as.numeric(obs_77$week)
obs_plot_77     <- obs_77[c("ID", "week", "score")]

obs_plot_77     <- obs_plot_77 %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_77      <- obs_plot_77 %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_77       <- ggplot() +
  geom_col(data = obs_sum_77,aes(x = week, y = Prop, fill = Grade),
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
P_time_77

#===============================================================================
# 3. Combine figures
#===============================================================================

combined_plot <- (
  (P_time_14_7 | P_time_77)
) +
  plot_annotation(
    tag_levels = "A"
  )
combined_plot

ggsave(
  "Figure7.eps",
  plot = combined_plot,
  device = grDevices::cairo_ps,
  width = 16,
  height = 12,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure7.tif",
  plot = combined_plot,
  device = "tiff",
  width = 16,
  height = 12,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "Figure7.pdf", width = 16, height = 12)
combined_plot
dev.off()






