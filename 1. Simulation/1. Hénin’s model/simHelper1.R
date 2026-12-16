#===============================================================================
# Purpose: Generate individual parameters
# Input: Typical parameter values and inter-individual variability 
#        from Hénin et al (2009)
# Output: Individual parameters
#===============================================================================
mod0 <- RxODE({
  # Parameters
  B0_0        = exp(TB0_0)
  B1_0        = exp(TB1_0)
  Emax_0      = exp(TEmax_0)
  B0_1        = exp(TB0_1)
  B1_1        = exp(TB1_1)
  Emax_1      = exp(TEmax_1)
  B0_2        = exp(TB0_2)
  B1_2        = exp(TB1_2)
  Emax_2      = exp(TEmax_2)
  K           = exp(TK + eta.K)  #/day
  ED50        = exp(TED50)
  thetaCRCL   = exp(TthetaCRCL)
  eta.logit   = eta.logit
  
  # Variable
  Q(0)      =  0;
  # ODE
  d/dt(Q)   = -K*Q
})