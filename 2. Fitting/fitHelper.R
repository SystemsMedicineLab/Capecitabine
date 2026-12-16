#===============================================================================
# Purpose: Define the ordinal model structure 
#
# Reference:
# nlmixr2lib tutorial, "Markov modeling", section "Create your model".
# https://nlmixr2.github.io/nlmixr2lib/articles/markov.html#create-your-model
#===============================================================================

mod <- function(){
  ini({
    # Parameters
    lB0_0      = log(8.28)
    lB0_1      = log(1.71)
    lB0_2      = log(2.94)
    lB1_0      = log(1.252)
    lB1_1      = log(14.48)
    lB1_2      = log(0.66)
    lEmax_0    = log(6.34)
    lEmax_1    = log(13.3)
    lEmax_2    = log(17.84)
    lK         = log(0.204/7)
    lED50      = log(25800)  
    
    # IIV
    eta.K + eta.logit ~ c(0.643,
                          0.806, 2.25)
  })
  model({
    B0_0      = exp(lB0_0)
    B0_1      = exp(lB0_1)
    B0_2      = exp(lB0_2)
    B1_0      = exp(lB1_0)
    B1_1      = exp(lB1_1)
    B1_2      = exp(lB1_2)
    Emax_0    = exp(lEmax_0)
    Emax_1    = exp(lEmax_1)
    Emax_2    = exp(lEmax_2)
    K         = exp(lK + eta.K)
    ED50      = exp(lED50)
    
    OCC0=0;    
    OCC1=0;
    OCC2=0;

    if (OCC==0) OCC0=1;
    if (OCC==1) OCC1=1;
    if (OCC==2) OCC2=1;
    
    B0        = OCC0*B0_0 + OCC1*B0_1 + OCC2*B0_2
    B1        = OCC0*B1_0 + OCC1*B1_1 + OCC2*B1_2
    Emax      = OCC0*Emax_0 + OCC1*Emax_1 + OCC2*Emax_2

    # Variable
    Q(0)      =  0;
    # ODE
    d/dt(Q)   = -K*Q;
    
    # Output: logits
    # eta.logit is applied to logit_P_HFS0 and logit_P_HFS_le1
    logit_P_HFS0    = B0 - (Emax * Q) / (Q + ED50) + 0.0065 * (CRCL - CRCL_median) + eta.logit
    logit_P_HFS_le1 = B0 - (Emax * Q) / (Q + ED50) + 0.0065 * (CRCL - CRCL_median) + eta.logit + B1
    # Output: probabilities
    P_HFS0    = exp(logit_P_HFS0) / (1 + exp(logit_P_HFS0))
    P_HFS_le1 = exp(logit_P_HFS_le1) / (1 + exp(logit_P_HFS_le1))
    P_HFS1    = P_HFS_le1 - P_HFS0
    P_HFS2    = 1 - P_HFS_le1

    curr0=0;    
    curr1=0;
    curr2=0;
    
    if (SCORE==0) curr0=1;
    if (SCORE==1) curr1=1;
    if (SCORE==2) curr2=1;
    
    llP0 <- curr0*log(P_HFS0)
    llP1 <- curr1*log(P_HFS1)
    llP2 <- curr2*log(P_HFS2)

    llMarkov <- llP0 + llP1 + llP2
    ll(err) ~ llMarkov
    
  })
}



