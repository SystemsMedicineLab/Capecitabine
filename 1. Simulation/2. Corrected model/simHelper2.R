#===============================================================================
# Purpose: Calculate weekly dose accumulation (Q)
# Input: Dosing information and parameters
# Output: Weekly dose accumulation (Q)
#===============================================================================
mod <- RxODE({
  # Parameters
  K         = exp(lK)  #/day
  # Variable
  Q(0)      =  0;
  # ODE
  d/dt(Q)   = -K*Q
  
})