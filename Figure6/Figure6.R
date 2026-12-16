# ==============================================================================
#
# This script aims to explore the model application on 
# DPYD variant-guided dose reduction. 
# 
# Three DPD activity-dose combinations in Table S2 are simulated using 
# "Simulation.R" for 30 weeks. All other parameters were fixed at their 
# nominal values.
#     - A. K=0.0077 /week, dose = 1875 mg BID. 
#       Intermediate metaboliser (activity scoreb 1.5)
#     - B. K=0.0055  /week, dose = 1250 mg BID. 
#       Intermediate metaboliser (activity scoreb 1.0)
#     - C. K=0.00275 /week, dose = 2500 mg BID. 
#       Poor metaboliser (activity scoreb 0.5)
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
obs_IM1.5         <- read.csv("IM1.5.csv",stringsAsFactors = F)
obs_IM1.5$week    <- as.numeric(obs_IM1.5$week)
obs_plot_IM1.5    <- obs_IM1.5[c("ID", "week", "score")]

obs_plot_IM1.5    <- obs_plot_IM1.5 %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_IM1.5     <- obs_plot_IM1.5 %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_IM1.5      <- ggplot() +
  geom_col(data = obs_sum_IM1.5,aes(x = week, y = Prop, fill = Grade),
           position = "fill",width = 0.9,color = "white",
           linewidth = 0.2,alpha = 0.95) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 24),
    legend.position = "none",
    axis.title = element_text(size = 24),
    plot.title = element_text(size = 24, hjust = 0.5),
    legend.title = element_text(size = 24),
    legend.text = element_text(size = 24),
    axis.text.x = element_text(size = 24),
    axis.text.y = element_text(size = 24),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
P_time_IM1.5


#===============================================================================
# 2. P v TIME (g/week)  -  K = 0.102*0.5/week  50% dose
#===============================================================================
obs_IM1         <- read.csv("IM1.csv",stringsAsFactors = F)
obs_IM1$week    <- as.numeric(obs_IM1$week)
obs_plot_IM1     <- obs_IM1[c("ID", "week", "score")]

obs_plot_IM1     <- obs_plot_IM1 %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_IM1      <- obs_plot_IM1 %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_IM1       <- ggplot() +
  geom_col(data = obs_sum_IM1,aes(x = week, y = Prop, fill = Grade),
           position = "fill",width = 0.9,color = "white",
           linewidth = 0.2,alpha = 0.95) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 24),
    legend.position = "none",
    axis.title = element_text(size = 24),
    plot.title = element_text(size = 24, hjust = 0.5),
    legend.title = element_text(size = 24),
    legend.text = element_text(size = 24),
    axis.text.x = element_text(size = 24),
    axis.text.y = element_text(size = 24),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
P_time_IM1



#===============================================================================
# 3. P v TIME (g/week)  -  K = 0.102*0.25/week   normal dose
#===============================================================================
obs_poor         <- read.csv("Poor.csv",stringsAsFactors = F)
obs_poor$week    <- as.numeric(obs_poor$week)
obs_plot_poor     <- obs_poor[c("ID", "week", "score")]

obs_plot_poor     <- obs_plot_poor %>%
  group_by(week) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum_poor      <- obs_plot_poor %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )

P_time_poor       <- ggplot() +
  geom_col(data = obs_sum_poor,aes(x = week, y = Prop, fill = Grade),
           position = "fill",width = 0.9,color = "white",
           linewidth = 0.2,alpha = 0.95) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 24),
    legend.position = "none",
    axis.title = element_text(size = 24),
    plot.title = element_text(size = 24, hjust = 0.5),
    legend.title = element_text(size = 24),
    legend.text = element_text(size = 24),
    axis.text.x = element_text(size = 24),
    axis.text.y = element_text(size = 24),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
P_time_poor


#===============================================================================
# 5. Combine all 3 figures
#===============================================================================

combined_plot <- wrap_plots(
  P_time_IM1.5,
  P_time_IM1,
  P_time_poor,
  ncol = 3,
  widths = c(1, 1, 1),
  heights = c(1)
) +
  plot_annotation(tag_levels = "A")
combined_plot

ggsave(
  "Figure6.eps",
  plot = combined_plot,
  device = grDevices::cairo_ps,
  width = 24,
  height = 6,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure6.tif",
  plot = combined_plot,
  device = "tiff",
  width = 24,
  height = 6,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "Figure6.pdf", width = 24, height = 6)
combined_plot
dev.off()






