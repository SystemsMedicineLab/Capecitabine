#===============================================================================
# Purpose: Generate individual parameters
# Input: Typical parameter values and inter-individual variability 
#        from Hénin et al (2009)
# Output: Individual parameters
#===============================================================================
mod0 <- RxODE({
  # Parameters
  B0_0        = exp(lB0_0)
  B1_0        = exp(lB1_0)
  Emax_0      = exp(lEmax_0)
  B0_1        = exp(lB0_1)
  B1_1        = exp(lB1_1)
  Emax_1      = exp(lEmax_1)
  B0_2        = exp(lB0_2)
  B1_2        = exp(lB1_2)
  Emax_2      = exp(lEmax_2)
  K           = exp(lK + eta.K)  #/day
  ED50        = exp(lED50)
  eta.logit   = eta.logit
  crcl_val    = CRCL
  
  # Variable
  Q(0)      =  0;
  # ODE
  d/dt(Q)   = -K*Q
})