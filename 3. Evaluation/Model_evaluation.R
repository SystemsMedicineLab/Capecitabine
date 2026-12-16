# ==============================================================================
#
# This script simulates time profiles of Q and the probability of 
# each HFS grade using the corrected model for nStud virtual studies, 
# each containing nSub individuals.
#
# Use three helper files:
#   evaHepler1.R: Week 0: rxSolve with omega → get individual parameters 
#                 (fixed + random effects)
#
#   evaHepler2.R: Week 1-29: Use these parameters with rxSolve 
#                 (omega = NULL, no re-sampling) to calculate the weekly 
#                 dose accumulation (Q) for each individual
#
#   evaHepler3.R: Calculate weekly probability using corrected model and 
#                 randomly sample a HFS grade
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
# Typical parameter values and inter-individual variability (η_K and η_logit): 
#   - Obtained from fitted results 
#   - Random effects were sampled without considering uncertainty in fixed effects
#
# Creatinine clearance (mL/min)
#   - Use the same creatinine clearance as in the training data
#
# Settings: 400 patients over 30 weeks
# 
# After simulating all nSub individuals, we can get two datasets
#   - Time profile of Q and probability: "output_all.csv"
#   - Event table: "Event_all.csv"
#
# ==============================================================================

library(lotri)
library(tidyr)     
library(dplyr)     
library(rxode2)
library(nlmixr2)
library(ggplot2)
#===============================================================================
# 1. Load the ordinal model
#===============================================================================
source("evaHelper1.R")
source("evaHelper2.R")
source("evaHelper3.R")

#===============================================================================
# 2. Settings
#===============================================================================
Dose = 1250
BSA = 2
nWeeks = 29
nSub  = 400   
nStud = 100

#===============================================================================
# 3. Parameters
#===============================================================================
# Parameters from fitting results
fit = readRDS(file = "FOCEI_400.RDS")

fit_id <- as.numeric(unique(fit$ID))
fit_id

crcl_individual <- data.frame(
  id   = fit_id,
  CRCL = unique(fit$CRCL)  
)
crcl_individual

typical = fixef(fit)
typical

pars = typical
pars

omega <- fit$omega
omega

sigma <- lotri(add.sd ~ 0, prop.sd ~ 0)
sigma

#===============================================================================
# 4. Step 1: Week 0 - Generate individual parameters using rxSolve with omega
#===============================================================================
set.seed(123)

# Week 0 event (bid for 7 days)
et_week0 <- et(timeUnits="day") %>%
  et(amt = Dose*BSA, cmt = "Q", ii = 0.5, nbr.doses = 2) %>%
  et(c(0)) %>%
  et(id = 1:max(fit_id))

sim_week0 <- rxSolve(object = mod0,
                     params = pars,
                     events = et_week0,
                     omega  = omega,    
                     sigma  = sigma,
                     nSub   = nSub,
                     nStud  = nStud,
                     iCov   = crcl_individual)
out_week0 <- data.frame(sim_week0)
out_week0$time <- as.numeric(out_week0$time)

# Extract parameters and KQ at end of Week 0
individual_params <- out_week0 %>%
  select(sim.id, id, B0_0, B1_0, Emax_0, B0_1, B1_1, Emax_1,
         B0_2, B1_2, Emax_2, K, ED50, eta.logit, CRCL)
colnames(individual_params)[2] <- "ID"
individual_params$CRCL_median <- 75.5
#===============================================================================
# 5. Step 2: Week-by-week simulation using extracted parameters
#===============================================================================
simulate_patient_weekly <- function(ID, params_row, mod, ordinal, studyID) {
  # params_row: extracted parameters from Week 0
  
  # Convert to parameter vector for rxSolve
  # IMPORTANT: Include eta values, set omega=NULL so they don't get re-sampled
  params_vec <- c(
    lK = log(params_row$K)   
  )
  
  # Initializes
  Q_current <- 0
  stop_dosing <- FALSE
  current_score <- 0
  results_list <- list()
  event_list <- list()
  
  grade2_count <- 0          # Cumulative number of times reaching Grade 2
  dose_reduction <- 1.0      # 1=original dose
  permanently_stopped <- FALSE  
  stop_week <- -1
  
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
  
  # Week-by-week loop calculate dose accumulation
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
                          current_score = current_score,
                          studyID = studyID)
    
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
# 6. 100 studies simulation
#===============================================================================
all_results <- list()

for (nStu in 1:100) {
  print(paste0("nStudy: ", nStu))
  
  # Get individual parameters in nStu
  params_study <- individual_params[individual_params$sim.id == nStu, ]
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
        
        params_i <- params_study[params_study$ID == i, ]
        result_i <- simulate_patient_weekly(
          studyID    = nStu,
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
  
  out <- merge(
    params_study,
    output_results[, c("ID", "week", "score", "B0", "B1", "Emax",
                       "logit_P_HFS0", "logit_P_HFS_le1",
                       "P_HFS0", "P_HFS_le1", "P_HFS1", "P_HFS2", "P", "Q")],
    by = "ID"
  )
  
  out <- out %>%
    relocate(sim.id, .before = 1) %>%
    relocate(week, .after = ID)
  out <- out[order(out$ID, out$week), ]
  write.csv(out, file =paste0("output", nStu, ".csv") , row.names = F)
  
  output_events = output_events%>%
    relocate(ID, .before = 1)
  write.csv(output_events, file =paste0("Event", nStu, ".csv") , row.names = F)
}

# bind 100 study results
nStud=100
N <- nStud
lst <- vector("list", N)

for (s in seq_len(N)) {
  fn <- paste0("output", s, ".csv")
  if (!file.exists(fn)) { lst[[s]] <- NULL; next }
  dat <- read.csv(fn, stringsAsFactors = FALSE)
  lst[[s]] <- dat
}

all_out <- do.call(rbind, lst)
write.csv(all_out, "output_all.csv", row.names = FALSE)


# bind 100 study event table
lst_even <- vector("list", N)

for (s in seq_len(N)) {
  fn <- paste0("Event", s, ".csv")
  if (!file.exists(fn)) { lst_even[[s]] <- NULL; next }
  dat <- read.csv(fn, stringsAsFactors = FALSE)
  lst_even[[s]] <- dat
}

all_out_even <- do.call(rbind, lst_even)
write.csv(all_out_even, "Event_all.csv", row.names = FALSE)

Sys.time()



