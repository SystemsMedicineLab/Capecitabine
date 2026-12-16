# ==============================================================================
#
# This script simulates time profile of Q and the probability of each HFS for 
# nSub individuals using corrected model
#
# Use three helper files:
#   simHepler1: Week 0: rxSolve with omega → get individual parameters 
#               (fixed + random effects).
#
#   simHepler2: Week 1-29: Use these parameters with rxSolve 
#               (omega = NULL, no re-sampling) to calculate the weekly 
#               dose accumulation (Q) for each individual.
#
#   simHepler3: Calculate weekly probability using Henin's model and 
#               randomly sample a HFS grade.
#
# This ensures:
#   - Parameters generated once from omega
#   - Q calculated accurately by rxSolve
#   - No repeated parameter sampling
#
# Treatment Schedule: 
#   - 3-week cycle (2-week treatment and 1-week break until 30 weeks).
#   - Stop treatment when HFS grade reached 2
#   - Resume Second grade 2: reduce by 25%
#   -        Third grade 2: reduce by 50%
#   -        Forth grade 2: discontinuation
#
# Typical parameter values: 
#   - Obtained from Hénin et al (2009)
#   - Adjust parameter values for different scenario settings
#       - A. Ordinal model correction: K=0.102 v 0.0255 /week
#       - B. DPYD-guided dose reduction: 
#            (1) K=0.102  /week, 2500 mg BID
#            (2) K=0.0714 /week, 1875 mg BID
#            (3) K=0.051  /week, 1250 mg BID
#            (4) K=0.0255 /week, 2500 mg BID
#
# Inter-individual variability (η_K and η_logit): 
#   - Obtained from Hénin et al (2009). 
#   - Random effects are sampled without considering 
#     uncertainty in fixed effects
#
# Creatinine clearance (mL/min) was sampled from a log-normal distribution 
# from Paule et al (2012) using the same clinical trial
#   - mean(log(CRCL)) = 4.34, SD(log(CRCL)) = 0.349, range [26.9, 218.5]
#   - Paule et al (2012) Dose adaptation of capecitabine based on individual 
#     prediction of limiting toxicity grade: Evaluation by clinical trial 
#     simulation. Cancer Chemother. Pharmacol. 69, 447-455.
#     doi:10.1007/s00280-011-1714-9
#
# After simulating all nSub individuals, we can get two datasets
#   - Time profile of Q and probability: "data_nSub.csv"
#   - Event table: "Event_table.csv"
#
# Ten replicate studies generated using 10 different random seeds:
#   seed = 27,38,42,55,63,79,86,99,123,456
#
# ==============================================================================

library(lotri)
library(ggplot2)
library(tidyr)     
library(dplyr)     
library(rxode2)

n_cores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", unset = "1"))
setRxThreads(max(1, n_cores - 1))
cat("SLURM_CPUS_PER_TASK =", n_cores, " | rxode2 threads =", getRxThreads(), "\n")
set.seed(27)
#===============================================================================
# 1. Load models
#===============================================================================
source("simHelper1.R")
source("simHelper2.R")
source("simHelper3.R")

#===============================================================================
# 2. Settings
#===============================================================================
Dose = 1250
BSA = 2
nWeeks = 29
nSub  = 400
nStud = 1

#===============================================================================
# 3. Parameters
#===============================================================================
# Calculate CRCL
CRCL_logmean <- 4.34
CRCL_logsd   <- 0.349
CRCL_min     <- 26.9
CRCL_max     <- 218.5

set.seed(27)
crcl_individual <- numeric(nSub)
n_sampled <- 0
while (n_sampled < nSub) {
  crcl_candidate <- exp(rnorm(nSub, mean = CRCL_logmean, sd = CRCL_logsd))
  valid    <- crcl_candidate[crcl_candidate >= CRCL_min & crcl_candidate <= CRCL_max]
  n_needed <- nSub - n_sampled
  n_take   <- min(length(valid), n_needed)
  if (n_take > 0) {
    crcl_individual[(n_sampled + 1):(n_sampled + n_take)] <- valid[1:n_take]
    n_sampled <- n_sampled + n_take
  }
}

pars = c(TB0_0        = 4.14,
         TB0_1        = 0.855,
         TB0_2        = 1.47,
         TB1_0        = 0.626,
         TB1_1        = 7.24,
         TB1_2        = 0.330,
         TEmax_0      = 3.17,
         TEmax_1      = 6.65,
         TEmax_2      = 8.92,
         TK           = 0.102/7,
         TED50        = 12900)
pars = log(pars)

omega <- lotri(eta.K + eta.logit ~ c(0.643,
                                     0.806, 2.25))
omega

sigma <- lotri(add.sd ~ 0, prop.sd ~ 0)
sigma


#===============================================================================
# 4. Step 1: Week 0 - Generate individual parameters using rxSolve with omega
#===============================================================================
set.seed(27)
# Week 0 event (bid for 7 days)
et_week0 <- et(timeUnits="day") %>%
  et(amt = Dose*BSA, cmt = "Q", ii = 0.5, nbr.doses = 2) %>%
  et(c(0))


sim_week0 <- rxSolve(object = mod0,
                     params = pars,
                     events = et_week0,
                     omega  = omega,    
                     sigma  = sigma,
                     nSub   = nSub,
                     nStud  = nStud)
out_week0 <- data.frame(sim_week0)
out_week0$time <- as.numeric(out_week0$time)

# Extract parameters and KQ at end of Week 0
individual_params <- out_week0 %>%
  group_by(sim.id) %>%
  filter(time == 0) %>%
  ungroup() %>%
  select(sim.id, B0_0, B1_0, Emax_0, B0_1, B1_1, Emax_1,
         B0_2, B1_2, Emax_2, K, ED50, eta.logit)

individual_params$CRCL        <- crcl_individual
individual_params$CRCL_median <- 75.5

#===============================================================================
# 5. Step 2: Week-by-week simulation using extracted parameters
#===============================================================================
simulate_patient_weekly <- function(ID, params_row, mod, ordinal) {
  
  params_vec <- c(
    TK = log(params_row$K)
  )
  
  Q_current <- 0
  stop_dosing <- FALSE
  current_score <- 0
  results_list <- list()
  event_list <- list()
  
  # Reduced dose
  grade2_count <- 0          # Cumulative number of times reaching Grade 2
  dose_reduction <- 1.0      # 1=original dose
  permanently_stopped <- FALSE  
  stop_week <- -1
  # -------------------------
  
  week_result <- data.frame(
    ID = ID,
    week = 0,
    Q = Q_current,
    K = params_row[["K"]],
    eta.logit = params_row[["eta.logit"]],
    B0 = params_row[["B0_0"]],
    B1 = params_row[["B1_0"]],
    Emax = params_row[["Emax_0"]],
    score = 0,
    logit_P_HFS0 = 0,
    logit_P_HFS_le1 = 0,
    P_HFS0 = 0,
    P_HFS1 = 0,
    P_HFS_le1 = 0,
    P_HFS2 = 0,
    P = 0,
    is_dosing = TRUE,
    stopped = FALSE,
    permanently_stopped = FALSE,
    stop_week = -1,
    grade2_count = 0,
    dose_reduction = 1.0
  )
  
  results_list[[1]] <- week_result
  
  for (week in 0:(nWeeks)) {
    
    if (permanently_stopped) {
      is_dosing_week <- FALSE
    } else {
      cycle_week <- week %% 3
      is_dosing_week <- (cycle_week %in% c(0, 1)) & (!stop_dosing)
    }

    current_dose <- Dose * BSA * dose_reduction
    
    if (is_dosing_week) {
      et_week <- et(timeUnits="day") %>%
        et(amt = current_dose, cmt = "Q", ii = 0.5, nbr.doses = 14) %>%
        et(c(7))
    } else {
      et_week <- et(timeUnits="day") %>%
        et(c(7))
    }
    
    event_cols <- c("time","cmt","amt","ii","addl","evid")
    et_week_actual <- as.data.frame(et_week)
    missing <- setdiff(event_cols, names(et_week_actual))
    for (nm in missing) {
      if (nm == "cmt") {
        et_week_actual[[nm]] <- "(obs)"
      } else {
        et_week_actual[[nm]] <- NA
      }
    }
    et_week_actual <- et_week_actual[, event_cols]
    et_week_actual$time <- as.numeric(et_week_actual$time) + week * 7
    et_week_actual$ID <- ID
    event_list[[week + 1]] <- et_week_actual
    
    inits <- c(Q = Q_current)
    sim_week <- rxSolve(object = mod,
                        params = params_vec,
                        events = et_week,
                        inits = inits,
                        omega  = NULL,
                        sigma  = sigma,
                        nSub   = 1)
    
    Q_end <- tail(sim_week$Q, 1)
    Q_current <- Q_end
    
    ordinalSim <- ordinal(week = week+1,
                          ID = ID,
                          params = params_row,
                          Q = Q_current,
                          current_score = current_score)

    # Check dose and cessation
    if (!permanently_stopped) {
      if (ordinalSim$score == 2 && !stop_dosing) {
        # calculate number of grade2
        stop_dosing <- TRUE
        grade2_count <- grade2_count + 1
        stop_week <- week + 1

        if (grade2_count >= 4) {
          permanently_stopped <- TRUE
          stop_dosing <- TRUE   
        }
        
      } else if (stop_dosing && ordinalSim$score <= 1) {
        # resume dose
        stop_dosing <- FALSE
        
        if (grade2_count == 1) {
          dose_reduction <- 1.0        # original dose
        } else if (grade2_count == 2) {
          dose_reduction <- 0.75       # reduce by 25%
        } else if (grade2_count == 3) {
          dose_reduction <- 0.50       # reduce by 50%
        }
      }
    }
    
    week_result <- data.frame(
      ID = ID,
      week = week + 1,
      Q = Q_end,
      K = params_row[["K"]],
      eta.logit = params_row[["eta.logit"]],
      B0 = ordinalSim$B0,
      B1 = ordinalSim$B1,
      Emax = ordinalSim$Emax,
      score = ordinalSim$score,
      logit_P_HFS0 = ordinalSim$logit_P_HFS0,
      logit_P_HFS_le1 = ordinalSim$logit_P_HFS_le1,
      P_HFS0 = ordinalSim$P_HFS0,
      P_HFS1 = ordinalSim$P_HFS1,
      P_HFS_le1 = ordinalSim$P_HFS_le1,
      P_HFS2 = ordinalSim$P_HFS2,
      P = ordinalSim$P,
      is_dosing = is_dosing_week,
      stopped = stop_dosing,
      permanently_stopped = permanently_stopped,
      stop_week = stop_week,
      grade2_count = grade2_count,
      dose_reduction = dose_reduction
    )
    
    results_list[[week + 2]] <- week_result
    current_score <- ordinalSim$score
  }
  
  return(list(
    results = do.call(rbind, results_list),
    events = do.call(rbind, event_list)
  ))
}
#===============================================================================
# 6. Run simulation
#===============================================================================
all_results <- list()

# ============================
# Parallel setup (future + progressr)
# ============================

library(future)
library(future.apply)
library(progressr)


handlers(global = TRUE)      # Enable global progress handlers
handlers("progress")         # Use the default progress bar handler

# Use multisession (separate R sessions)
parallel::detectCores()
plan(multicore, workers = 7)
# ============================
# Run tasks in parallel
# ============================

with_progress({
  # Create a progressor that will update once per task
  p <- progressor(along = seq_len(nSub))   # N = number of parallel tasks
  
  res_list <- future_lapply(
    X = seq_len(nSub),                     # Indices of tasks to run
    FUN = function(i) {
      # Update progress bar and print a message for this task
      p(sprintf("Processing task %s", i))
      
      params_i <- individual_params[individual_params$sim.id == i, ]
      result_i <- simulate_patient_weekly(
        ID         = i,
        params_row = params_i,
        mod        = mod,
        ordinal    = ordinal 
      )
      return(result_i)
    },
    future.seed = TRUE                  # Make parallel RNG reproducible
  )
})

output_results <- do.call(rbind, lapply(res_list, function(x) x$results))
output_events <- do.call(rbind, lapply(res_list, function(x) x$events))

colnames(individual_params)[1] <- "ID"

out = merge(individual_params,
            output_results[c("ID", "week", "score", "B0", "B1", "Emax",
                             "logit_P_HFS0", "logit_P_HFS_le1", "P_HFS0", 
                             "P_HFS_le1", "P_HFS1", "P_HFS2", "P", "Q")],
            by = c("ID"))

out <- out %>%
  relocate(week, .after = ID)

out = out[order(out$ID,out$week),]
write.csv(out, paste0("data_", nSub, ".csv"), row.names = FALSE)

output_events = output_events%>%
  relocate(ID, .before = 1)
write.csv(output_events, "Event_table.csv", row.names = FALSE)

