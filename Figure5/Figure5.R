# ==============================================================================
#
# This script generates visual predictive check (VPC) to qualify 
# the corrected model.
# 
# The model evaluation dataset ("output_all.csv") is generated using 
# "Model_evaluation.R"
#   - The fraction of patients for each HFS grade was calculated weekly 
#   - Compare the observed fractions with the 90% prediction intervals (PIs) 
#     of the simulated fractions.
#
# R script:
#     - Model_evaluation.R : "3.Evaluation" folder
#
# ==============================================================================

library(ggplot2)
library(tidyr)     
library(dplyr)   

# ==========================================
# Observation
# ==========================================
obs                   <- read.csv("data_400.csv", stringsAsFactors = FALSE)
obs_plot              <- obs[c("ID", "week", "score")]
colnames(obs_plot)[2] <- "time"

obs_plot <- obs_plot %>%
  group_by(time) %>%
  summarise(
    p0 = mean(score == 0),
    p1 = mean(score == 1),
    p2 = mean(score == 2),
    .groups = "drop"
  ) 

obs_sum <- obs_plot %>%
  pivot_longer(cols = c(p0,p1,p2),
               names_to = "Grade",
               values_to = "Prop") %>%
  mutate(
    Grade = recode(Grade, p0="Grade0", p1="Grade1", p2="Grade2"),
    Grade = factor(Grade, levels = c("Grade2", "Grade1","Grade0"))
  )


# ==========================================
# Simulation
# ==========================================
Sim = read.csv("output_all.csv", stringsAsFactors = F)
out_trans = Sim
out_trans$week = as.numeric(out_trans$week)
simVPC_plot = out_trans[c("sim.id", "ID", "week", "score")]
colnames(simVPC_plot)[2:4] <- c('id', 'time', 'simSCORE')

simVPC_plot      <- simVPC_plot %>%
  group_by(sim.id, time) %>%
  summarise(
    p0 = mean(simSCORE == 0),
    p01 = mean(simSCORE <= 1),
    .groups = "drop"
  ) 

simVPC_sum  <- simVPC_plot[, c('sim.id', 'time', 'p0', 'p01')]
simVPC_quan <- simVPC_sum %>%
  group_by(time) %>%
  summarise(
    p0_lo  = quantile(p0,  0.05, na.rm = TRUE),
    p0_hi  = quantile(p0,  0.95, na.rm = TRUE),
    p01_lo = quantile(p01, 0.05, na.rm = TRUE),
    p01_hi = quantile(p01, 0.95, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(time)


VPC_plot <- ggplot() +
  geom_col(
    data = obs_sum,
    aes(x = time, y = Prop, fill = Grade),
    position = "fill",
    width = 0.9,
    color = "white",
    linewidth = 0.2,
    alpha = 0.95
  ) +
  geom_ribbon(
    data = simVPC_quan,
    aes(x = time, ymin = p01_lo, ymax = p01_hi),
    fill = "grey20",
    alpha = 0.20
  ) +
  geom_ribbon(
    data = simVPC_quan,
    aes(x = time, ymin = p0_lo, ymax = p0_hi),
    fill = "steelblue4",
    alpha = 0.18
  ) +
  geom_line(data = simVPC_quan, aes(x = time, y = p01_lo), linetype = 2) +
  geom_line(data = simVPC_quan, aes(x = time, y = p01_hi), linetype = 2) +
  geom_line(data = simVPC_quan, aes(x = time, y = p0_lo),  linetype = 2) +
  geom_line(data = simVPC_quan, aes(x = time, y = p0_hi),  linetype = 2) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = "Time (week)", y = "Probability") +
  theme_bw() +
  theme(
    legend.position          = "none",
    axis.title               = element_text(size = 20),
    plot.title               = element_text(size = 20, hjust = 0.5),
    legend.title             = element_text(size = 20),
    legend.text              = element_text(size = 20),
    axis.text.x              = element_text(size = 20),
    axis.text.y              = element_text(size = 20)
  )
VPC_plot

ggsave(
  "Figure5.eps",
  plot = VPC_plot,
  device = grDevices::cairo_ps,
  width = 8,
  height = 6,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure5.tif",
  plot = VPC_plot,
  device = "tiff",
  width = 8,
  height = 6,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)


pdf(file = "Figure5.pdf", width = 8, height = 6)
VPC_plot
dev.off()

