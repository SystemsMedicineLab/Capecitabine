# ==============================================================================
#
# This script conducts local sensitivity analysis
#
# Test B0, B1, Emax, ED50, thetaCRCL
# Generate three groups of plot:
#   1. current grade = 0, parameter B0_0, B1_0, Emax_0... plot grade0,1,2
#   2. current grade = 1, parameter B0_1, B1_1, Emax_1... plot grade0,1,2
#   3. current grade = 2, parameter B0_2, B1_2, Emax_2... plot grade0,1,2
#
# Fixed parameters: Q = 2500mg(day, BID) * 7 * 2 = 30000 mg/week
# CRCL = 120 mL/min 
# Value from paper: Steef et al (2011) Higher body mass index is associated
# with higher fractional creatinine excretion in healthy subjects.Nephrology 
# Dialysis Transplantation.
# doi: 10.1093/ndt/gfq850
#
# ==============================================================================

rm(list=ls())

library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(scales)
library(GGally)
library(patchwork)

source("FigureS2_helper.R")

# Baseline parameters from Table 2 
# Set state: 0,1,2
params_by_state <- list(
  "0" = list(B0 = 4.14,  B1 = 0.626, Emax = 3.17, ED50 = 12900, thetaCRCL = 0.0065),
  "1" = list(B0 = 0.855, B1 = 7.24,  Emax = 6.65, ED50 = 12900, thetaCRCL = 0.0065),
  "2" = list(B0 = 1.47,  B1 = 0.330, Emax = 8.92, ED50 = 12900, thetaCRCL = 0.0065)
)

# Fixed Q value
fixed_params <- c(
  Q        = 30000, # mg 
  CRCL      = 120,  # mL/min
  eta.logit = 0
)

# Define parameter fold change
fold_changes <- c(1/5, 1/4, 1/3, 1/2, 1, 2, 3, 4, 5)
fold_labels  <- c("1/5", "1/4", "1/3", "1/2", "1", "2", "3", "4", "5")
param_names  <- c("B0", "B1", "Emax", "ED50", "thetaCRCL")

# Plot settings
param_colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")
param_shapes <- c(16, 15, 17, 18, 25)

plot_list <- list()

for (state in 0:2) {
  
  # baseline_params kept as a global in case FigureS1_helper.R uses it
  baseline_params <- params_by_state[[as.character(state)]]
  
  baseline_probs <- Prob(
    fixed_params = fixed_params,
    B0           = baseline_params$B0,
    B1           = baseline_params$B1,
    Emax         = baseline_params$Emax,
    ED50         = baseline_params$ED50,
    thetaCRCL    = baseline_params$thetaCRCL
  )
  
  param_labels <- c(paste0("B0_", state), paste0("B1_", state),
                    paste0("Emax_", state), "ED50", "thetaCRCL")
  
  sensitivity_results <- lapply(param_names, function(param) {
    Sensitivity(param, baseline_params[[param]], baseline_probs)
  })
  all_results <- do.call(rbind, sensitivity_results)
  all_results$param_label <- factor(all_results$parameter,
                                    levels = param_names, labels = param_labels)
  
  # Plot
  plot_data <- all_results %>%
    pivot_longer(
      cols = starts_with("Grade_"),
      names_to = "Grade",
      values_to = "absolute_change_P",
      names_prefix = "Grade_"
    ) %>%
    mutate(Grade = factor(paste("Grade", Grade),
                          levels = c("Grade 0", "Grade 1", "Grade 2")))
  
  plot_data <- plot_data[!(plot_data$parameter == "B1" & plot_data$Grade == "Grade 0"), ]
  
  plot_list[[state + 1]] <- ggplot(plot_data, aes(x = fold_change, y = absolute_change_P,
                                                  color = param_label, shape = param_label)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black",
               linewidth = 0.8, alpha = 0.6) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "gray",
               linewidth = 0.6, alpha = 0.4) +
    geom_line(linewidth = 1.2, alpha = 0.85) +
    geom_point(size = 3, alpha = 1) +
    facet_wrap(~ Grade, scales = "free_y", ncol = 3) +
    scale_x_log10(breaks = fold_changes, labels = fold_labels) +
    scale_y_continuous(
      limits = c(-1, 1),
      breaks = seq(-1, 1, by = 0.2),
      labels = c("-1","-0.8","-0.6","-0.4","-0.2","0","0.2","0.4","0.6","0.8","1")
    ) +
    scale_color_manual(values = param_colors, name = "Parameter") +
    scale_shape_manual(values = param_shapes, name = "Parameter") +
    labs(
      x = "Parameter fold change",
      y = "Absolute change in probability",
      title = paste0("Current HFS = Grade ", state)
    ) +
    theme_bw() +
    theme(
      plot.tag = element_text(size = 20),
      axis.title   = element_text(size = 20),
      plot.title   = element_text(size = 20, hjust = 0.5),
      strip.text   = element_text(size = 20),
      legend.title = element_text(size = 20),
      legend.text  = element_text(size = 20),
      axis.text.x  = element_text(size = 18),
      axis.text.y  = element_text(size = 18)
    )
}


# Combine three plots
SensPlot_0 <- plot_list[[1]]
SensPlot_1 <- plot_list[[2]]
SensPlot_2 <- plot_list[[3]]

combined_plot <- (
  SensPlot_0 /
    SensPlot_1 /
    SensPlot_2
) +
  plot_annotation(
    tag_levels = "A"
  )
combined_plot

ggsave(
  "FigureS2.eps",
  plot = combined_plot,
  device = grDevices::cairo_ps,
  width = 18,
  height = 18,
  onefile = FALSE,
  fallback_resolution = 300,
  bg = "white"
)

ggsave(
  filename = "FigureS2.tif",
  plot = combined_plot,
  device = "tiff",
  width = 18,
  height = 18,
  units = "in",
  dpi = 300,
  compression = "lzw",
  bg = "white"
)

pdf(file = "FigureS2.pdf", width = 18, height = 18)
combined_plot
dev.off()


