# ==============================================================================
#
# This script aims to generate 100- and 20-patient datasets.
# 
# Training data of 20 or 100 individuals is randomly sampled from 
# 400 patients following a uniform distribution.
#
# ==============================================================================

rm(list=ls())
set.seed(27)

# read training data (n=400)
dat <- read.csv("data_400.csv", stringsAsFactors = FALSE)
ev  <- read.csv("Event_table.csv", stringsAsFactors = FALSE)

# Uniform distribution sampling
n_sample <- 20

u       <- runif(n_sample)
ids     <- unique(floor(u * 400) + 1)
while(length(ids) < n_sample) {
  extra <- floor(runif(1) * 400) + 1
  ids   <- unique(c(ids, extra))
}

dat     <- dat[dat$ID %in% ids, ]
id_map <- data.frame(
  old_ID = unique(dat$ID),
  new_ID = 1:length(unique(dat$ID))
)
dat$ID <- id_map$new_ID[match(dat$ID, id_map$old_ID)]
write.csv(dat, "data_20.csv", row.names = FALSE)

ev <- ev[ev$ID %in% ids, ]
ev$ID <- id_map$new_ID[match(ev$ID, id_map$old_ID)]
write.csv(ev, "Event_table.csv", row.names = FALSE)


