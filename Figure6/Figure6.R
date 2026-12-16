# ==============================================================================
#
# This script generates Transition rate estimation to evaluate the model's 
# ability to predict grade transitions.
# 
# The model evaluation dataset ("output_all.csv") is generated using 
# "Model_evaluation.R"
#   - Transition rates: the fraction of that specific transition from
#     all transitions 
#   - Compare the observed transition rates with the 5th to 95th percentiles 
#     of the simulated transitions.
#
# R script:
#     - Model_evaluation.R : "3.Evaluation" folder
#
# ==============================================================================

library(ggplot2)
library(tidyr)     
library(dplyr)

#===============================================================================
# Observation
#==============================================================================
dat = read.csv("data_400.csv")
dat_trans = dat
dat_trans$week = as.numeric(dat_trans$week)
dat_trans_plot = dat_trans[c("ID", "week", "score")]

dat_trans_plot = dat_trans_plot %>%
  arrange(ID, week) %>%
  group_by(ID) %>%
  mutate(
    prev_score = lag(score),
    scoreFactor = ifelse(
      is.na(prev_score),
      NA_character_,
      paste0("TR", prev_score, score)  
    )
  ) %>%
  ungroup() %>%
  dplyr::select(-prev_score)   

#Summary transition number
all_TR = paste0("TR", rep(0:2, each=3), 0:2)
# Total number of individuals
n_people_dat <- length(unique(dat_trans_plot$ID))
# Total weeks
n_weeks_dat <- length(unique(dat_trans_plot$week)) - 1

# Probability of certain transition pair
dat_TR_counts = dat_trans_plot %>%
  filter(!is.na(scoreFactor)) %>%
  mutate(scoreFactor = factor(scoreFactor, levels = all_TR)) %>%
  count(scoreFactor) %>%
  tidyr::complete(scoreFactor, fill = list(n = 0)) %>%
  mutate(prob = n / n_weeks_dat / n_people_dat) 


# ==========================================
# Simulation
# ==========================================
Sim = read.csv("output_all.csv", stringsAsFactors = F)
out_trans = Sim
out_trans$week = as.numeric(out_trans$week)
trans_plot = out_trans[c("sim.id", "ID", "week", "score")]

trans_plot = trans_plot %>%
  arrange(ID, sim.id, week) %>%
  group_by(ID, sim.id) %>%
  mutate(
    prev_score = lag(score),
    scoreFactor = ifelse(
      is.na(prev_score),
      NA_character_,
      paste0("TR", prev_score, score)  
    )
  ) %>%
  ungroup() %>%
  dplyr::select(-prev_score)   

# Total number of individuals
n_people <- length(unique(trans_plot$ID))
# Total weeks
n_weeks <- length(unique(trans_plot$week)) - 1

TR_counts = trans_plot %>%
  filter(!is.na(scoreFactor)) %>%
  mutate(scoreFactor = factor(scoreFactor, levels = all_TR)) %>%
  count(sim.id, scoreFactor) %>%
  tidyr::complete(sim.id, scoreFactor, fill = list(n = 0))%>%
  mutate(prob = n / n_weeks / n_people)  #number of transition/individual/week


TR_prob_quan = TR_counts %>%        
  group_by(scoreFactor) %>%
  summarise(
    Q5  = quantile(prob, 0.05),
    Q95 = quantile(prob, 0.95),
    .groups = "drop"
  )


Transition <- ggplot(TR_counts, aes(x = prob)) +
  geom_histogram(bins = 30, color = "black", fill = "grey80") +
  geom_vline(data = TR_prob_quan, aes(xintercept = Q5),
             linetype = 2, linewidth = 0.6) +
  geom_vline(data = TR_prob_quan, aes(xintercept = Q95),
             linetype = 2, linewidth = 0.6) +
  geom_vline(data = dat_TR_counts, aes(xintercept = prob),
             linetype = 1, linewidth = 0.8) +
  facet_wrap(~ scoreFactor, scales = "free") +
  scale_x_continuous(
    expand = expansion(mult = c(0.05, 0.1))
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    x = "Fraction of transition",
    y = "Number of simulated datasets"
  ) +
  theme_bw() +
  theme(
    legend.position = "top",
    axis.title = element_text(size = 24),
    plot.title = element_text(size = 20, hjust = 0.5),
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 20),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    panel.spacing = unit(0.4, "cm"),
    plot.margin = margin(t = 20, r = 30, b = 20, l = 20, unit = "pt"),
    strip.text = element_text(size = 20)
  )
Transition

ggsave(
  "Figure6.eps",
  plot = Transition,
  device = grDevices::cairo_ps,
  width = 16,
  height = 12,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "Figure6.tif",
  plot = Transition,
  device = "tiff",
  width = 16,
  height = 12,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "Figure6.pdf", width = 16, height = 12)
Transition
dev.off()

