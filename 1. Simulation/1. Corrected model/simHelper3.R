#===============================================================================
# Purpose: Calculate weekly probabilities for each grade
#          and randomly sample scores based on these probabilities
# Input: Individual parameters and weekly Q
# Output: Weekly probabilities and scores
#===============================================================================
ordinal = function(week, ID, params, Q, current_score){
  # params is a vector containing all parameters for an individual
  # Qtime is a data frame containing Q at each time point (e.g. seq(0,210,7) days)
  B0_0        = params[["B0_0"]]
  B1_0        = params[["B1_0"]]
  Emax_0      = params[["Emax_0"]]
  B0_1        = params[["B0_1"]]
  B1_1        = params[["B1_1"]]
  Emax_1      = params[["Emax_1"]]
  B0_2        = params[["B0_2"]]
  B1_2        = params[["B1_2"]]
  Emax_2      = params[["Emax_2"]]
  K           = params[["K"]]
  ED50        = params[["ED50"]]
  CRCL        = params[["CRCL"]]
  CRCL_median = params[["CRCL_median"]]
  eta.logit   = params[["eta.logit"]]
  
  sim = data.frame(K               = unname(as.numeric(params[("K")])),
                   Q               = Q,
                   score           = current_score,
                   B0              = 0,
                   B1              = 0,
                   Emax            = 0,
                   logit_P_HFS0    = 0,
                   logit_P_HFS_le1 = 0,
                   P_HFS0          = 0,
                   P_HFS_le1       = 0,
                   P_HFS1          = 0,
                   P_HFS2          = 0,
                   P               = 0)
  
  # Evaluate the probabilities at the current state
  if (sim$score == 0){
    B0      = B0_0
    B1      = B1_0
    Emax    = Emax_0
  }
  if (sim$score == 1){
    B0      = B0_1
    B1      = B1_1
    Emax    = Emax_1
  }
  if (sim$score == 2){
    B0      = B0_2
    B1      = B1_2
    Emax    = Emax_2
  }
  
  # Output: logits
  logit_P_HFS0    = B0 - (Emax * Q) / (Q + ED50) + 0.0065 * (CRCL - CRCL_median) + eta.logit
  logit_P_HFS_le1 = B0 + B1 - (Emax * Q) / (Q + ED50) + 0.0065 * (CRCL - CRCL_median) + eta.logit
  # Output: probabilities
  P_HFS0    = exp(logit_P_HFS0) / (1 + exp(logit_P_HFS0))
  P_HFS_le1 = exp(logit_P_HFS_le1) / (1 + exp(logit_P_HFS_le1))
  P_HFS1    = P_HFS_le1 - P_HFS0
  P_HFS2    = 1 - P_HFS_le1
  
  # Generate a random sample and then update the state
  set.seed(27 + ID*10000 + week*10)
  P = rxunif(0, 1)
  if (P <= P_HFS0){
    score   = 0
  }
  if ((P > P_HFS0) & (P <= P_HFS_le1)){
    score   = 1
  }
  if (P > P_HFS_le1){
    score   = 2
  }
  
  sim$B0               = B0
  sim$B1               = B1
  sim$Emax             = Emax
  sim$logit_P_HFS0     = logit_P_HFS0
  sim$logit_P_HFS_le1  = logit_P_HFS_le1
  sim$P_HFS0           = P_HFS0
  sim$P_HFS_le1        = P_HFS_le1
  sim$P_HFS1           = P_HFS1
  sim$P_HFS2           = P_HFS2
  sim$P                = P
  sim$score            = score

  
  sim$B0 = as.numeric(sim$B0)
  sim$B1 = as.numeric(sim$B1)
  sim$Emax = as.numeric(sim$Emax)
  sim$logit_P_HFS0 = as.numeric(sim$logit_P_HFS0)
  sim$logit_P_HFS_le1 = as.numeric(sim$logit_P_HFS_le1)
  sim$P_HFS0 = as.numeric(sim$P_HFS0)
  sim$P_HFS_le1 = as.numeric(sim$P_HFS_le1)
  sim$P_HFS1 = as.numeric(sim$P_HFS1)
  sim$P_HFS2 = as.numeric(sim$P_HFS2)
  sim$P = as.numeric(sim$P)
  
  return(sim)

}
