#===============================================================================
# Purpose: 
#     - Calculate probability of each grade using corrected model
#     - Calculate change in probability at different parameter fold change
#===============================================================================

#probability calculation
Prob <- function(fixed_params, B0, B1, Emax, ED50, thetaCRCL) {
  
  Q = fixed_params[["Q"]]
  CRCL = fixed_params[["CRCL"]]
  eta.logit = fixed_params[["eta.logit"]]
  
  # Calculate logit for P[HFS = 0]
  logit_P_HFS0    = B0 - (Emax * Q) / (Q + ED50) + thetaCRCL * (CRCL - 75.5) + eta.logit
  # Calculate logit for P[HFS <= 1]
  logit_P_HFS_le1 = B0 + B1 - (Emax * Q) / (Q + ED50) + thetaCRCL * (CRCL - 75.5) + eta.logit
  
  # Convert logits to probabilities using inverse logit
  P_HFS0    = exp(logit_P_HFS0) / (1 + exp(logit_P_HFS0))
  P_HFS_le1 = exp(logit_P_HFS_le1) / (1 + exp(logit_P_HFS_le1))
  P_HFS1    = P_HFS_le1 - P_HFS0
  P_HFS2    = 1 - P_HFS_le1
  
  return(list(P_HFS0 = P_HFS0, P_HFS1 = P_HFS1, P_HFS2 = P_HFS2))
}


# Sensitivity Analysis Function 
Sensitivity <- function(param_name, baseline_value, baseline_probs) {
  results <- data.frame(
    fold_change = fold_changes,
    fold_label = fold_labels,
    Grade_0 = numeric(length(fold_changes)),
    Grade_1 = numeric(length(fold_changes)),
    Grade_2 = numeric(length(fold_changes)),
    parameter = param_name
  )
  
  for (i in 1:length(fold_changes)) {
    # Create parameter list copy
    params <- baseline_params
    # Modify target parameter
    params[[param_name]] <- baseline_value * fold_changes[i]
    # Calculate probabilities
    probs <- Prob(
      fixed_params   =fixed_params,
      B0             =params$B0,
      B1             =params$B1,
      Emax           =params$Emax,
      ED50           =params$ED50,
      thetaCRCL      =params$thetaCRCL
    )
    
    # Calculate ABSOLUTE probability change from baseline
    results$Grade_0[i] <- probs$P_HFS0 - baseline_probs$P_HFS0
    results$Grade_1[i] <- probs$P_HFS1 - baseline_probs$P_HFS1
    results$Grade_2[i] <- probs$P_HFS2 - baseline_probs$P_HFS2
  }
  
  return(results)
}