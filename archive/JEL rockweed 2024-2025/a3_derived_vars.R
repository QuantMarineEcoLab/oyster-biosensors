# Script goals: 
# 1) create variables like: % of time open, number of switches
# It would be nice to do mean valve opening amplitude or max valve opening amplitude but I don't think I can do that with the data I have.

# Selina Cheng
# July 15 2025

# ------ SET UP ------
# Load libraries
library(tidyverse)
library(data.table)
library(lubridate)
library(zoo)

rm(list=ls())

# ----- LOAD DATA -----
# # Load manual annotation 
oyster_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/rockweed_corrected_status_and_manual.txt")

# Fix minute time
oyster_dat <- oyster_dat %>%
  mutate(minute_floor = as.POSIXct(minute_floor, format = "%Y/%m/%d %I:%M:%S %p", 
                                   tz = "EST"))

# With the new status...create some new variables
oyster_dat$status_numeric <- ifelse(oyster_dat$status == "open", 1, 0)
oyster_dat$change <- c(diff(oyster_dat$status_numeric),0)

# -------------- Hourly dataset -----------------------
# Create some derived variables
# Assign each minute data point to the correct hour
oyster_dat <- oyster_dat %>%
  mutate(hour_floor_est = floor_date(minute_floor, "hour"))

# Aggregate into hourly
# For each hour how long was the oyster open?
# Count how many times oyster opened and closed per hour
oyster_dat_hourly <- oyster_dat %>%
  group_by(hour_floor_est, oyster_id, vars, tidal_zone, treatment, sensor) %>%
  summarize(num_open_event = sum(change == 1),
            num_close_event = sum(change == -1),
            num_switch_event = sum(change != 0),
            time_open = sum(status_numeric),
            pct_time_open = time_open/60)

# Save hourly data
oyster_dat_hourly <- oyster_dat_hourly %>%
  mutate(hour_floor_est = format(hour_floor_est, format = "%Y-%m-%d %H:%M:%S"))

filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data", paste0("rockweed_hourly.csv"))

oyster_dat_hourly %>%
  write_csv(file = filename)

# --------------- Daily dataset --------------------
# Create one for daily?
oyster_dat <- oyster_dat %>%
  mutate(date = date(minute_floor))

oyster_dat_daily <- oyster_dat %>%
  group_by(date, oyster_id, vars, tidal_zone, treatment, sensor) %>%
  summarize(num_open_event = sum(change == 1),
            num_close_event = sum(change == -1),
            num_switch_event = sum(change != 0),
            time_open = sum(status_numeric),
            pct_time_open = time_open/(60*24))

# Save daily data
filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data", paste0("rockweed_daily.csv"))

oyster_dat_daily %>%
  write_csv(file = filename)

# # -------------- Event dataset ------------------
# ## I stopped here because I have to do this per oyster which...is that worth it?
# # Assort oysters into events
# # Use RLE to quickly calculate runs
# runs <- rle(oyster_dat$new_status)
# runs <- data.frame(new_status = runs$values, length = runs$lengths)
# runs$change_rows <- c(which(oyster_dat$change != 0), NA)
# 
# # Create df for "open" runs
# runs_open <- runs %>%
#   filter(new_status == "open") %>%
#   mutate(event_id = paste0(new_status, "_", row_number()))
# runs_open$change_rows[nrow(runs_open)] <- nrow(oyster_dat_1min)
# 
# # Expand runs by length
# rows <- c()
# for(n in 1:nrow(runs_open)){
#   temp <- seq(from = (runs_open$change_rows[n] - runs_open$length[n] + 1), 
#               length.out = runs_open$length[n])
#   rows <- c(rows, temp)
# }
# 
# # Create df where rows are open, assign event_id
# runs_open_df <- data.frame(event_id = rep(runs_open$event_id, runs_open$length),
#                            change_rows = rows)
# 
# # Create df for "closed" runs
# runs_close <- runs %>% 
#   filter(new_status == "closed") %>%
#   mutate(event_id = paste0(new_status, "_", row_number()))
# 
# rows <- c()
# for(n in 1:nrow(runs_close)){
#   temp <- seq(from = (runs_close$change_rows[n] - runs_close$length[n] + 1), 
#               length.out = runs_close$length[n])
#   rows <- c(rows, temp)
# }
# 
# runs_closed_df <- data.frame(event_id = rep(runs_close$event_id, runs_close$length),
#                              change_rows = rows)
# 
# # Combine "closed" and "open" event id dfs
# runs_df <- rbind(runs_closed_df, runs_open_df)
# 
# # Bind runs_df with oyster_dat_1min
# oyster_dat_events <- left_join(oyster_dat_1min, runs_df, by = c("index" = "change_rows"))
# 
# # Do events match up exactly with status? 
# start <- Sys.time()
# test <- c()
# for(n in 1:nrow(oyster_dat_events)){
#   temp <- grepl(oyster_dat_events$new_status[n], oyster_dat_events$event_id[n])
#   test <- c(test, temp)
# }
# end <- Sys.time()
# end-start
# 
# # yes. sick
# sum(test) == nrow(oyster_dat_events) # TRUE
# 
# # Create events dataset
# oyster_dat_events <- oyster_dat_events %>%
#   group_by(event_id) %>%
#   summarize(length_minute = n(),
#             start_time = min(minute_floor_est),
#             end_time = max(minute_floor_est))
# 
# # order by start time
# oyster_dat_events <- oyster_dat_events %>%
#   arrange(start_time)
# 
# # Save files
# oyster_dat_events %>%
#   mutate(start_time = format(start_time, format = "%Y-%m-%d %H:%M:%S")) %>%
#   mutate(end_time = format(end_time, format = "%Y-%m-%d %H:%M:%S")) %>%
#   write.table(file = file.path(output_dir, "JEL-continuous-oyster6_event.csv"),
#               append = F, sep = ",", na = "NA", dec = ".", row.names = F, col.names = T)

