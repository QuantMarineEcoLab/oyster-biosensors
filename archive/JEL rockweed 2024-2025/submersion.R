# Set up
library(tidyverse)
library(data.table)
library(lubridate)
library(zoo)
library(suntools)

# Mean rm function
mean_trim <- function(x){mean(x, trim = 0.25, na.rm = T)}

# Read in temp data
temp_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/temp_1min.csv")

temp_dat <- temp_dat %>%
  select(-timestamp_utc)

bare_temp_dat <- temp_dat %>%
  filter(logger == "JEL_bare")

subtid_temp_dat <- temp_dat %>%
  filter(logger == "JEL_subtid")

rockweed_temp_dat <- temp_dat %>%
  filter(logger == "JEL_rckwd")

# All timestamp cols are equal so we can do rowwise differences
all.equal(rockweed_temp_dat$timestamp_est, bare_temp_dat$timestamp_est)

all.equal(rockweed_temp_dat$timestamp_est, subtid_temp_dat$timestamp_est)

all.equal(bare_temp_dat$timestamp_est, subtid_temp_dat$timestamp_est)

# If subtidal data spikes, it's exposed
# Let's do a 6 hr rolling average.
setDT(subtid_temp_dat)
start_time <- Sys.time()
subtid_temp_dat[, avg_subtidal_temp := frollapply(x = temp_c, n = 360, fill = NA, 
                                                align = "center", FUN = mean_trim)]
end_time <- Sys.time()
end_time - start_time

# Ok now get resid between subtidal temp and rolling avg.
subtid_temp_dat <- subtid_temp_dat %>%
  mutate(resid_subtidal = temp_c - avg_subtidal_temp)

# If resid of subtidal and rolling avg is greater than 1, flag it
subtid_temp_dat <- subtid_temp_dat %>%
  mutate(submerged = ifelse(abs(resid_subtidal) > 1, "exposed", "submerged"))

# On either side of the subtidal stuff, detect.... ------

# for JEL_bare, if difference between JEL_bare temp and subtidal temp > 0.7, flag it
bare_temp_dat <- bare_temp_dat %>%
  mutate(resid_subtidal = temp_c - subtid_temp_dat$temp_c,
         # resid_rckweed = rockweed_temp_dat$temp_c - subtid_temp_dat$temp_c,
         submerged = ifelse(abs(resid_subtidal) > 0.7, "exposed", "submerged"))
         # submerged = ifelse(abs(resid_subtidal) >= 0.7 | abs(resid_rckweed) >= 0.7, "exposed", "submerged"))

# Set rockweed emergence to be same as bare
rockweed_temp_dat <- rockweed_temp_dat %>%
  mutate(submerged = bare_temp_dat$submerged)

# Ok let's just drop the NAs 
bare_temp_dat <- bare_temp_dat %>%
  filter(!is.na(submerged))

# Let's do RLE of bare resid
# Run length encoding
runs <- rle(bare_temp_dat$submerged)
runs <- data.frame(submerged = runs$values, length = runs$lengths)

# Make submergence numeric
bare_temp_dat$status_numeric <- ifelse(bare_temp_dat$submerged == "submerged", 1, 0)
# See where status changes
bare_temp_dat$change <- c(diff(bare_temp_dat$status_numeric),0)
# Change rows is the row where the status ends
runs$change_rows <- c(which(bare_temp_dat$change != 0), NA)

# Diffs represent status of (n+1) being different from (n)
# A diff of 1 means an oyster changed from closed to open
# A diff of -1 means an oyster changed from open to closed
# When change != 0, it coincides with the end of a status (not the beginning of a new status)

# Flag is TRUE if the status needs to be changed to match previous value
# The status is probably erroneous (flag = T) if the length of the run is < 5
runs$flag <- ifelse(runs$length <= 45 & runs$submerged == "exposed", T, F)

# runs$flag <- ifelse(runs$length < 100 & runs$submerged == "submerged", T, F)

# If runs_length is submerged, < 100
# If runs_length is exposed, < 20

# Create new col for corrected oyster status
bare_temp_dat$new_submerged <- bare_temp_dat$submerged

# Get runs of T only
runs_fix <- runs %>% dplyr::filter(flag)
# Drop the first one since that flag is just because the timeseries is short
runs_fix <- runs_fix[-1,]
rownames(runs_fix) <- NULL

runs_fix$change_rows <- ifelse(is.na(runs_fix$change_rows), nrow(bare_temp_dat), runs_fix$change_rows)

runs_fix$time <- bare_temp_dat$timestamp_est[runs_fix$change_rows]

# runs_fix <- runs_fix %>% 
#   filter(submerged == "submerged")

# runs_fix$first_row <- runs_fix$change_rows - runs_fix$length + 1
# runs_fix$last_row <- runs_fix$change_rows
# bare_temp_dat$new_submerged[first_row:last_row] <- lag(bare_temp_dat$submerged[first_row])

# Change status for runs of T flags
for(m in 1:nrow(runs_fix)){
  # Get first row of issues
  first_row <- runs_fix$change_rows[m]-runs_fix$length[m]+1

  # Get last row of issues
  last_row <- runs_fix$change_rows[m]
  
  # new_status <- bare_temp_dat$submerged[first_row - 1]
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
  
  # setDF(bare_temp_dat)
  # browser()
  # From first row to last row, change status to the one before the first row
  bare_temp_dat$new_submerged[(first_row:last_row)] <- "submerged"
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
}

# Now do it again but make a flag for submerged, < 100

# Let's do RLE of bare resid
# Run length encoding
runs <- rle(bare_temp_dat$new_submerged)
runs <- data.frame(submerged = runs$values, length = runs$lengths)

# Make submergence numeric
bare_temp_dat$status_numeric <- ifelse(bare_temp_dat$new_submerged == "submerged", 1, 0)
# See where status changes
bare_temp_dat$change <- c(diff(bare_temp_dat$status_numeric),0)
# Change rows is the row where the status ends
runs$change_rows <- c(which(bare_temp_dat$change != 0), NA)

# Diffs represent status of (n+1) being different from (n)
# A diff of 1 means an oyster changed from closed to open
# A diff of -1 means an oyster changed from open to closed
# When change != 0, it coincides with the end of a status (not the beginning of a new status)

# Flag is TRUE if the status needs to be changed to match previous value
# The status is probably erroneous (flag = T) if the length of the run is < 5
runs$flag <- ifelse(runs$length < 150 & runs$submerged == "submerged", T, F)

# If runs_length is submerged, < 100
# If runs_length is exposed, < 20

# Get runs of T only
runs_fix <- runs %>% dplyr::filter(flag)

runs_fix$change_rows <- ifelse(is.na(runs_fix$change_rows), nrow(bare_temp_dat), runs_fix$change_rows)

runs_fix$time <- bare_temp_dat$timestamp_est[runs_fix$change_rows]

# runs_fix <- runs_fix %>% 
#   filter(submerged == "submerged")

# runs_fix$first_row <- runs_fix$change_rows - runs_fix$length + 1
# runs_fix$last_row <- runs_fix$change_rows
# bare_temp_dat$new_submerged[first_row:last_row] <- lag(bare_temp_dat$submerged[first_row])

# Change status for runs of T flags
for(m in 1:nrow(runs_fix)){
  # Get first row of issues
  first_row <- runs_fix$change_rows[m]-runs_fix$length[m]+1
  
  # Get last row of issues
  last_row <- runs_fix$change_rows[m]
  
  # new_status <- bare_temp_dat$new_submerged[first_row - 1]
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
  
  # setDF(bare_temp_dat)
  # browser()
  # From first row to last row, change status to the one before the first row
  bare_temp_dat$new_submerged[(first_row:last_row)] <- "exposed"
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
}

# Correct End spike -------
# # So checked RLEs for exposed and submerged times. NOW detect last sign change ...
# # Add sunset and sunrise time for bare
# bare_temp_dat <- bare_temp_dat %>%
#   mutate(sunrise_time = sunriset(matrix(c(-70.867448,43.090337), nrow = 1),
#                                  timestamp_est,
#                                  direction = "sunrise", 
#                                  POSIXct.out = T)[[2]],
#          sunset_time = sunriset(matrix(c(-70.867448, 43.090337), nrow = 1),
#                                 timestamp_est,
#                                 direction = "sunset", 
#                                 POSIXct.out = T)[[2]],
#          day_night = ifelse(timestamp_est > sunrise_time & timestamp_est <= sunset_time, 
#                             "day", "night"))

# Get time for end of each "exposed" event
# Let's do RLE of bare resid
runs <- rle(bare_temp_dat$new_submerged)
runs <- data.frame(submerged = runs$values, length = runs$lengths)

 # Make submergence numeric
bare_temp_dat$status_numeric <- ifelse(bare_temp_dat$new_submerged == "submerged", 1, 0)
# See where status changes
bare_temp_dat$change <- c(diff(bare_temp_dat$status_numeric),0)
# Change rows is the row where the status ends
runs$change_rows <- c(which(bare_temp_dat$change != 0), nrow(bare_temp_dat))

# Get the day/night where change_rows happens
runs$tod <- bare_temp_dat$day_night[runs$change_rows]

# Filter to just exposed events
runs_exposed <- runs %>% filter(submerged == "exposed")

for(n in 1:nrow(runs_exposed)){
  first_row <- (runs_exposed$change_rows[n]-runs_exposed$length[n]+1)
  last_row <- (runs_exposed$change_rows[n])
  
  # Get just the exposed event
  temp_dat <- bare_temp_dat[first_row:last_row,]
  
  # Get diffs in temperature
  temp_dat$diffs <- c(0,diff(temp_dat$temp_c))
  
  # get sign of diff
  temp_dat$sign <- sign(temp_dat$diffs)
  
  # When sign changes
  temp_dat$change_sign <- c(0,diff(temp_dat$sign))
  
  # Get last sign change
  sign_changes <- data.frame(change_sign = temp_dat$change_sign, row_name = rownames(temp_dat))
  sign_changes <- sign_changes %>% 
    filter(change_sign != 0)
  
  
  last_spike_row <- (first_row + as.numeric(sign_changes$row_name[nrow(sign_changes)])-1)
  
  print(paste0("row ", n, "last spike row: ", last_spike_row))
  
  if((nrow(sign_changes) > 0)){
  # Change bare temp dat rows to exposed
  bare_temp_dat$new_submerged[last_spike_row:last_row] <- "submerged"
  }
}

# Set rockweed status to be same as bare status ------
rockweed_temp_dat <-rockweed_temp_dat %>%
  filter(!is.na(submerged)) %>%
  mutate(new_submerged = bare_temp_dat$new_submerged)

# Make subtidal RLE too -- submerged sections can't be shorter than 200
# Exposed sections can't be less than 30
subtid_temp_dat <- subtid_temp_dat %>%
  filter(!is.na(temp_c)) %>%
  mutate(submerged = ifelse(is.na(submerged), "submerged", submerged)) %>%
  mutate(new_submerged = submerged)

# Let's do RLE of bare resid
# Run length encoding
runs <- rle(subtid_temp_dat$submerged)
runs <- data.frame(submerged = runs$values, length = runs$lengths)

# Make submergence numeric
subtid_temp_dat$status_numeric <- ifelse(subtid_temp_dat$submerged == "submerged", 1, 0)
# See where status changes
subtid_temp_dat$change <- c(diff(subtid_temp_dat$status_numeric),0)
# Change rows is the row where the status ends
runs$change_rows <- c(which(subtid_temp_dat$change != 0), NA)

# Diffs represent status of (n+1) being different from (n)
# A diff of 1 means an oyster changed from closed to open
# A diff of -1 means an oyster changed from open to closed
# When change != 0, it coincides with the end of a status (not the beginning of a new status)

# Flag is TRUE if the status needs to be changed to match previous value
# The status is probably erroneous (flag = T) if the length of the run is < 5
# submerged sections can't be shorter than 200
runs$flag <- ifelse(runs$length < 200 & runs$submerged == "submerged", T, F)

# Get runs of T only
runs_fix <- runs %>% dplyr::filter(flag)
# Drop the first one since that flag is just because the timeseries is short
rownames(runs_fix) <- NULL

runs_fix$change_rows <- ifelse(is.na(runs_fix$change_rows), nrow(subtid_temp_dat), runs_fix$change_rows)

runs_fix$time <- subtid_temp_dat$timestamp_est[runs_fix$change_rows]

# runs_fix <- runs_fix %>% 
#   filter(submerged == "submerged")

# runs_fix$first_row <- runs_fix$change_rows - runs_fix$length + 1
# runs_fix$last_row <- runs_fix$change_rows
# bare_temp_dat$new_submerged[first_row:last_row] <- lag(bare_temp_dat$submerged[first_row])

# Change status for runs of T flags
for(m in 1:nrow(runs_fix)){
  # Get first row of issues
  first_row <- runs_fix$change_rows[m]-runs_fix$length[m]+1
  
  # Get last row of issues
  last_row <- runs_fix$change_rows[m]
  
  # setDF(bare_temp_dat)
  # browser()
  # From first row to last row, change status to the one before the first row
  subtid_temp_dat$new_submerged[(first_row:last_row)] <- "exposed"
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
}

# Now change exposed for subtidal
# Run length encoding
runs <- rle(subtid_temp_dat$new_submerged)
runs <- data.frame(submerged = runs$values, length = runs$lengths)

# Make submergence numeric
subtid_temp_dat$status_numeric <- ifelse(subtid_temp_dat$new_submerged == "submerged", 1, 0)
# See where status changes
subtid_temp_dat$change <- c(diff(subtid_temp_dat$status_numeric),0)
# Change rows is the row where the status ends
runs$change_rows <- c(which(subtid_temp_dat$change != 0), NA)

# Diffs represent status of (n+1) being different from (n)
# A diff of 1 means an oyster changed from closed to open
# A diff of -1 means an oyster changed from open to closed
# When change != 0, it coincides with the end of a status (not the beginning of a new status)

# Flag is TRUE if the status needs to be changed to match previous value
# The status is probably erroneous (flag = T) if the length of the run is < 5
# Exposed sections can't be less than 30
runs$flag <- ifelse(runs$length <= 30 & runs$submerged == "exposed", T, F)

# Get runs of T only
runs_fix <- runs %>% dplyr::filter(flag)

rownames(runs_fix) <- NULL

runs_fix$change_rows <- ifelse(is.na(runs_fix$change_rows), nrow(subtid_temp_dat), runs_fix$change_rows)

runs_fix$time <- subtid_temp_dat$timestamp_est[runs_fix$change_rows]

# runs_fix <- runs_fix %>% 
#   filter(submerged == "submerged")

# runs_fix$first_row <- runs_fix$change_rows - runs_fix$length + 1
# runs_fix$last_row <- runs_fix$change_rows
# bare_temp_dat$new_submerged[first_row:last_row] <- lag(bare_temp_dat$submerged[first_row])

# Change status for runs of T flags
for(m in 1:nrow(runs_fix)){
  # Get first row of issues
  first_row <- runs_fix$change_rows[m]-runs_fix$length[m]+1
  
  # Get last row of issues
  last_row <- runs_fix$change_rows[m]
  
  # setDF(bare_temp_dat)
  # browser()
  # From first row to last row, change status to the one before the first row
  subtid_temp_dat$new_submerged[(first_row:last_row)] <- "submerged"
  
  # print(bare_temp_dat$new_submerged[(first_row:last_row)])
}


# Now add air temp -------
airtemp <- fread("~/Documents/UNH MS Degree/Repos/grbglmet_475369/GRBGLMET.csv", skip=2)

# Time is in EST
airtemp <- airtemp %>%
  mutate(timestamp_est = mdy_hm(DateTimeStamp))

airtemp <- airtemp %>%
  select(timestamp_est, ATemp)

airtemp <- airtemp %>%
  rename("temp_c" = ATemp)

# Create 1 min dataset
# Linear interpolation
timeladder <- seq(from = min(airtemp$timestamp_est), 
                  to = max(airtemp$timestamp_est), 
                  by = "min")

timeladder_df <- data.frame(timestamp_est = timeladder)

# join "timeladder" with original data
airtemp_1min <- full_join(timeladder_df, airtemp, by = c("timestamp_est"))

# Linear interpolate between datapoints
airtemp_1min <- airtemp_1min %>%
  mutate(temp_c = zoo::na.approx(temp_c, na.rm= F))

airtemp_1min <- airtemp_1min %>%
  mutate(logger = "air")

####### end
# Recombine into df ----------
temp_dat_tide <- rbindlist(list(bare_temp_dat, rockweed_temp_dat, subtid_temp_dat, airtemp_1min), fill = T)

#13:30
tz(temp_dat_tide$timestamp_est) <- "America/Jamaica"

# Add sunset and sunrise time
temp_dat_tide <- temp_dat_tide %>%
  mutate(sunrise_time = sunriset(matrix(c(-70.867448,43.090337), nrow = 1),
                                 timestamp_est,
                                 direction = "sunrise", 
                                 POSIXct.out = T)[[2]],
         sunset_time = sunriset(matrix(c(-70.867448, 43.090337), nrow = 1),
                                timestamp_est,
                                direction = "sunset", 
                                POSIXct.out = T)[[2]],
         day_night = ifelse(timestamp_est > sunrise_time & timestamp_est <= sunset_time, 
                            "day", "night"))


# Test...save df
temp_dat_tide$timestamp_est <- format(temp_dat_tide$timestamp_est, format = "%Y-%m-%d %H:%M:%S")
temp_dat_tide$sunrise_time <- format(temp_dat_tide$sunrise_time, format = "%Y-%m-%d %H:%M:%S")
temp_dat_tide$sunset_time <- format(temp_dat_tide$sunset_time, format = "%Y-%m-%d %H:%M:%S")

filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis", paste0("temp_tide.csv"))

# filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis", paste0("compare_airtemp.csv"))

temp_dat_tide %>%
  write_csv(filename)

test <- temp_dat_tide %>%
  select(logger, timestamp_est)

# # Let's get a quick QAQC check?
# # Look at runs of submerged in bare_temp_dat
# # Let's do RLE of bare resid
# # Run length encoding
# runs_qaqc <- rle(bare_temp_dat$new_submerged)
# runs_qaqc <- data.frame(new_submerged = runs_qaqc$values, length = runs_qaqc$lengths)
# 
# # Make submergence numeric
# bare_temp_dat$status_numeric <- ifelse(bare_temp_dat$new_submerged == "submerged", 1, 0)
# # See where status changes
# bare_temp_dat$change <- c(diff(bare_temp_dat$status_numeric),0)
# # Change rows is the row where the status ends
# runs_qaqc$change_rows <- c(which(bare_temp_dat$change != 0), NA)
# 
# runs_qaqc$time <- bare_temp_dat$timestamp_est[runs_qaqc$change_rows]
# 
# 
# runs_sub <- runs_qaqc %>% filter(new_submerged == "submerged")
# # How many submergence periods are greater than...600? = 10 hrs
# runs_fully_missed <- runs_qaqc %>% filter(new_submerged == "exposed", length < 100)
# # Ok, so I miss maybe 
# 
# # How many submergence periods are greater than...420? = 7 hrs
# runs_partly_missed <- runs_sub %>% filter(length > 420)








