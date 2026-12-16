# ==============================================================================
#
# This script aims to generate observation duration of 6, 12, 18, 24.
# 
# Shorter durations are truncated from 30-week datasets.
#
# ==============================================================================

library(dplyr)

dat <- read.csv("data_400.csv", stringsAsFactors = FALSE)

# Set duration
#  unit: week
dat <- dat %>%
  filter(week <= 18)

write.csv(dat, "data_400.csv", row.names = FALSE)

event <- read.csv("Event_table.csv", stringsAsFactors = FALSE)

# unit: day
event <- event %>%
  filter(time <= 18*7)

event <- event[!(event$time == 18*7 & event$cmt == "Q"), ]

write.csv(event, "Event_table.csv", row.names = FALSE)










