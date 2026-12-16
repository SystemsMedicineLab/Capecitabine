# ==============================================================================
#
# This script aims to assess the time profiles for KPD model and probability of 
# AEs under Hénin’s model.
# 
# To assess Hénin’s model, K is reduced to 25% of its nominal value 
# to represent a slow metaboliser (Offer et al, 2014).
#   Offer, et al (2014). Comparative functional analysis of dpyd variants of 
#   potential clinical relevance to dihydropyrimidine dehydrogenase activity. 
#   Cancer Res. 74, 2545-2554. DOI: 10.1158/0008-5472.can-13-2482.
#
# Two scenarios are simulated using "Simulation.R" for 30 weeks. All other 
# parameters are fixed at their nominal values.
#     - A. K=0.102  /week, dose = 2500 mg BID 
#     - B. K=0.0255 /week, dose = 2500 mg BID 
#
# R script:
#     - Simulation.R: "1.Simulation/1.Hénin’s model" folder
#
# ==============================================================================


rm(list=ls())
library(tidyr)
library(ggplot2)
library(dplyr)
library(patchwork)

#===============================================================================
# 1. KQ v TIME (g/week)  -  K = 0.102/week
#===============================================================================
obs_K         <- read.csv("K.csv",stringsAsFactors = F)
obs_K$week    <- as.numeric(obs_K$week)
obs_K$Q       <- obs_K$Q/1000  #g
obs_K$KQ      <- obs_K$K * obs_K$Q * 7 #g/week

percentile_K  <- obs_K %>%
  group_by(week) %>%
  summarise(
    KQ_p2.5  = quantile(KQ, 0.025),
    KQ_p50   = quantile(KQ, 0.500),
    KQ_p97.5 = quantile(KQ, 0.975)
  )

KQTIME_K      <- ggplot(percentile_K, aes(x = week)) +
  geom_ribbon(aes(ymin = KQ_p2.5, ymax = KQ_p97.5), fill = "#E87A4C", alpha = 0.3) +
  geom_line(aes(y = KQ_p50),   color = "#A83D1A", linewidth = 1.2) +
  geom_line(aes(y = KQ_p2.5),  color = "#E87A4C", linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = KQ_p97.5), color = "#E87A4C", linewidth = 0.8, linetype = "dashed") +
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(0, 31),
    breaks = seq(0, 30, 5),
    minor_breaks = seq(0, 30, 1)
  ) +
  scale_y_log10(
    limits = c(0.1, 40),
    breaks = c(0.1, 1, 10, 20, 40),
    minor_breaks = c(seq(0.1, 1, 0.1), seq(1, 9, 1), seq(1, 4, 1)*10)
  )+
  labs(
    x = "Time (week)",
    y = "K*Q (g/week)"
  ) +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 20),
    legend.position = "top",
    axis.title = element_text(size = 18),
    plot.title = element_text(size = 18, hjust = 0.5),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
KQTIME_K

#===============================================================================
# 2. P v TIME   -   K = 0.102/week
#===============================================================================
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
# 3. KQ v TIME (g/week)  -  K = 0.0255/week
#===============================================================================
obs_025K         <- read.csv("0.25K.csv",stringsAsFactors = F)
obs_025K$week    <- as.numeric(obs_025K$week)
obs_025K$Q       <- obs_025K$Q/1000  #g
obs_025K$KQ      <- obs_025K$K * obs_025K$Q * 7 #g/week

percentile_025K  <- obs_025K %>%
  group_by(week) %>%
  summarise(
    KQ_p2.5  = quantile(KQ, 0.025),
    KQ_p50   = quantile(KQ, 0.500),
    KQ_p97.5 = quantile(KQ, 0.975)
  )

KQTIME_025K      <- ggplot(percentile_025K, aes(x = week)) +
  geom_ribbon(aes(ymin = KQ_p2.5, ymax = KQ_p97.5), fill = "#E87A4C", alpha = 0.3) +
  geom_line(aes(y = KQ_p50),   color = "#A83D1A", linewidth = 1.2) +
  geom_line(aes(y = KQ_p2.5),  color = "#E87A4C", linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = KQ_p97.5), color = "#E87A4C", linewidth = 0.8, linetype = "dashed") +
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(0, 31),
    breaks = seq(0, 30, 5),
    minor_breaks = seq(0, 30, 1)
  ) +
  scale_y_log10(
    limits = c(0.1, 40),
    breaks = c(0.1, 1, 10, 20, 40),
    minor_breaks = c(seq(0.1, 1, 0.1), seq(1, 9, 1), seq(1, 4, 1)*10)
  )+
  labs(
    x = "Time (week)",
    y = "K*Q (g/week)"
  ) +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 20),
    legend.position = "top",
    axis.title = element_text(size = 18),
    plot.title = element_text(size = 18, hjust = 0.5),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 10, r = 15, b = 10, l = 10, unit = "pt")
  )
KQTIME_025K


#===============================================================================
# 4. P v TIME  -  K = 0.0255/week
#===============================================================================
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
  (KQTIME_K | KQTIME_025K) /
    (P_time_K | P_time_025K)
) +
  plot_annotation(
    tag_levels = "A"
  )
combined_plot

ggsave(
  "Figure1.eps",
  plot = combined_plot,
  device = grDevices::cairo_ps,
  width = 16,
  height = 12,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure1.tif",
  plot = combined_plot,
  device = "tiff",
  width = 16,
  height = 12,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "Figure1.pdf", width = 16, height = 12)
combined_plot
dev.off()
