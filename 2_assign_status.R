# Script goals: assign open/closed in oyster behavior data

# Selina Cheng
# Created May 8, 2026
# Last modified July 10, 2026
# ----- SET UP ---------
rm(list=ls())

# Load libraries
library(tidyverse)
library(lubridate)
library(data.table)
library(zoo)

source("functions.R")

# Before this step, you should make sure your data are fully clean (cleaned in steps 0 and 1 but also clean your data in JMP first).

#------- Read in data ------ 
# Read in manually clean data
dat <- fread("~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data/4_combined/manual_clean_for_analysis_2026-04-17_v3.txt")

dat <- dat %>%
  mutate(timestamp_est = parse_date_time(timestamp_est, "%y/%m/%d %I:%M:%S %p"))

# ---- Evaluate data missingness ------
# Add in any missing timestamps before using rolling window
# Create full time series for your data 
timeladder <- seq(min(dat$timestamp_est),max(dat$timestamp_est),by="15 min")
timeladder_df <- data.frame(timestamp_est = timeladder)

# For all oysters, join each oyster's timeseries with the full timeladder
oyster_list <- unique(dat$oyster_id)
dat_list <- vector(mode =  "list", length = length(oyster_list))

for(n in 1:length(oyster_list)){
  temp_dat <- dat %>%
    filter(oyster_id == oyster_list[[n]])
  
  # join "timeladder" with original data
  df_full <- dplyr::full_join(timeladder_df, temp_dat, by = "timestamp_est")
  df_full$oyster_id <- oyster_list[[n]]
  
  dat_list[[n]] <- df_full
}

full_time_dat <- rbindlist(dat_list)

# Creates a summary of missing and present data for each oyster
biosensor_summary <- full_time_dat %>%
  group_by(oyster_id) %>%
  summarize(missing = sum(is.na(mean_voltage)),
            data_present = n() - missing,
            pct_na = missing/n(),
            pct_present = data_present/n())

# ---- Make some functions -------
mean_rm <- function(x){mean(x, na.rm = T)}
max_rm <- function(x){max(x, na.rm = T)}
min_rm <- function(x){min(x, na.rm = T)}

# Drop some columns that are no longer relevant
full_time_dat <- full_time_dat %>%
  select(-any_of(c("vars", "sensor", "logger", "tidal_zone", "treatment")))

full_time_dat <- left_join(full_time_dat, oyster_schema, by = "oyster_id")
  
# ---- Begin identifying open/closed -----
# Make it a data.table
setDT(full_time_dat)

# Now create rolling min and max
# Set rolling window over 12 hrs (each time interval/row is 15 min, so a 12 hour window would be:
# 60 min / 15 min * 12 hours = 48).
full_time_dat[, min := frollapply(x = mean_voltage, n = 48, fill = NA, align = "center", FUN = min_rm), by = oyster_id]
full_time_dat[, max := frollapply(x = mean_voltage, n =  48, FUN = max_rm,
                               fill = NA, align = "center"), by = oyster_id]

# Fill in leading and lagging NAs for mean ------- 
# Where the rolling min and rolling max are NA, fill with most recent non NA value
oyster_list <- unique(full_time_dat$oyster_id)
dat_list <- vector(mode =  "list", length = length(oyster_list))

# For each oyster...fill with most recent non NA value
for(n in 1:length(oyster_list)){
  temp <- full_time_dat %>%
    filter(oyster_id == oyster_list[[n]])
  
  temp$min[1:100] <- zoo::na.locf(temp$min[1:100], fromLast = T)
  temp$min[(nrow(temp)-100):nrow(temp)] <- na.locf(temp$min[(nrow(temp)-100):nrow(temp)])
  
  temp$max[1:100] <- zoo::na.locf(temp$max[1:100], fromLast = T)
  temp$max[(nrow(temp)-100):nrow(temp)] <- na.locf(temp$max[(nrow(temp)-100):nrow(temp)])
  
  dat_list[[n]] <- temp
}

dat_df <- rbindlist(dat_list)

# Drop NAs in dataset
dat_df <- dat_df %>%
  filter(!is.na(mean_voltage))

# I used different thresholds for winter vs summer data, but you shouldn't need to do that in your data.
# # Create winter range
# dat_df <- dat_df %>%
#   mutate(winter_status = ifelse(lubridate::month(timestamp_est) %in% c(12, 1, 2, 3, 4), "winter",
#                                 "not winter"))
# 
# # Create winter range
# dat_df <- dat_df %>%
#   group_by(oyster_id, winter_status) %>%
#   mutate(winter_range = diff(range(mean_voltage, na.rm=T))) %>%
#   ungroup()

# Use 20% threshold for open/closed. Some papers (Lavaud et al. 2024) also use 10% threshold.
dat_df <- dat_df %>%
  group_by(oyster_id) %>%
  mutate(voltage_norm = (mean_voltage - min)/(max - min),
         range = diff(range(mean_voltage, na.rm = T))) %>%
  # So if the max-min is very small, that's probably because the oyster is closed.
  # So assign closed automatically if the difference between the max and min is very small compared to the range of the data.
  mutate(status = ifelse((max-min) < 0.1, "closed",
                                       ifelse(voltage_norm >= 0.2, "open", "closed")))

# Now drop nas from dat_df
dat_df <- dat_df %>%
  filter(!is.na(mean_voltage))

# see rle_status function in script functions.R
# For each group of oysters, if there is an opening event less than 8 rows long, maybe it has been assigned erroneously. Switch it back to closed. That's what "rle_status" does.
for(n in 1:length(oyster_list)){
  temp_dat <- dat_df %>%
    filter(oyster_id == oyster_list[[n]])
  
  temp_dat <- rle_status(temp_dat, "status", "open", 8)

  dat_list[[n]] <- temp_dat
}

dat_df2 <- rbindlist(dat_list)

# recombine data -----
dat_df2 <- dat_df2 %>%
  select(-c("range", "status", "status_numeric","change"))

full_codes_save <- dat_df2
full_codes_save$timestamp_est <- format(full_codes_save$timestamp_est, 
                                        format = "%Y-%m-%d %H:%M:%S")
# Save codes
# Write the file name that you want
write.csv(full_codes_save, file = "~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data/4_combined/ch2_oyster_coding_final_2026-05-12.csv", row.names=F)



