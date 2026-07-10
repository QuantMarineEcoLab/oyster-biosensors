# combine temp, tide, WQ, morph data.
# Heights for temp loggers
# Bare Intertidal: -0.213 NAVD88 m = 0.493 m MLLW (+/-): 0.106 meter
# Rockweed Intertidal: -0.188 NAVD88 m = 0.518 (+/-): 0.106 meter
# Drew Cage: -0.178 NAVD88 m
library(tidyverse)
library(lubridate)
library(data.table)
rm(list=ls())

# ----- LOAD DATA -----
# # Load manual annotation 
oyster_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/rockweed_corrected_status_and_manual.txt")

# Fix minute time
oyster_dat <- oyster_dat %>%
  mutate(minute_floor = as.POSIXct(minute_floor, format = "%Y/%m/%d %I:%M:%S %p", 
                                   tz = "UTC"))

# With the new status...create some new variables
oyster_dat$status_numeric <- ifelse(oyster_dat$new_status == "open", 1, 0)

# Read in temp data
temp_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/temp_tide.csv")

# Read in wq data
wq_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/wq_1min.csv")

# Read in tide data
# tide_dat <-fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/tide_15min.csv")

# # Interpolate tide data to 1 min
# tide_dat <- tide_dat %>%
#   select(sites, JEL_timestamp_est, mllw_ft) %>%
#   mutate(JEL_timestamp_est = lubridate::ceiling_date(JEL_timestamp_est, "min"))
# 
# # Create 1 min dataset
# # Linear interpolation
# timeladder <- seq(from = min(tide_dat$JEL_timestamp_est), 
#                   to = max(tide_dat$JEL_timestamp_est), 
#                   by = "min")
# 
# timeladder_df <- data.frame(JEL_timestamp_est = timeladder)
# 
# # join "timeladder" with original data
# tide_dat <- full_join(timeladder_df, tide_dat, by = c("JEL_timestamp_est"))
# 
# # Linear interpolate between datapoints
# tide_dat <- tide_dat %>%
#   mutate(sites = "Dover Point| Piscataqua River| New Hampshire",
#          mllw_ft = zoo::na.approx(mllw_ft))

# Add treatment to temp_dat
# And oyster dat
oyster_dat <- oyster_dat %>%
  mutate(treatment_full = ifelse(treatment %in% c("rep1", "rep2"), "subtidal",
                                 ifelse(treatment ==  "rockweed", "rockweed", "bare")))

temp_dat <- temp_dat %>%
  mutate(treatment_full = ifelse(grepl("bare", logger), "bare", 
                                 ifelse(grepl("subtid", logger), "subtidal", "rockweed")))

temp_dat <- temp_dat %>%
  filter(logger != "air")

# Join everything..
# Add temp data
oyster_dat_full <- left_join(oyster_dat, temp_dat, by = join_by(minute_floor == timestamp_est, treatment_full))

# Add WQ data
oyster_dat_full <- left_join(oyster_dat_full, wq_dat, by = join_by(minute_floor == timestamp_est))

# Add tide data
# oyster_dat_full <- left_join(oyster_dat_full, tide_dat, by = join_by(minute_floor == JEL_timestamp_est))

# ------ ADD MORPHOLOGICAL DATA -------
morph_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/schema/JEL_field_data_morphology.csv")

morph_dat <- morph_dat %>%
  mutate(timepoint = ifelse(date == "2025-04-17", "final", "initial"))

# Make morph dat wide
morph_dat_wide <- pivot_wider(data = morph_dat, id_cols = c(oyster_id),
                              names_from = (timepoint), 
                              values_from = c(length_mm, width_mm, depth_mm, survival))

oyster_dat_full$oyster_id <- as.character(oyster_dat_full$oyster_id)

# Combine oyster data with morph dat
oyster_dat_full <- left_join(oyster_dat_full, morph_dat_wide, by = "oyster_id")

# Drop a couple of columns
oyster_dat_full <- oyster_dat_full %>%
  select(-c("minute_floor_unixtime", "vars", "sensor", "final_status", "death_time",
            "row_id","diffs", "range", "flag","event", "event_range", "status", "status_numeric.x", "change.x", "status_numeric.y", "change.y", "submerged", "site", "depth", "temp_c.y"))

oyster_dat_full <- oyster_dat_full %>%
  rename(temp_c = "temp_c.x")

# 43.09245849498938, -70.86509353201075
# Bare Intertidal: -0.213 NAVD88 m = 0.493 m MLLW (+/-): 0.106 meter
# Rockweed Intertidal: -0.188 NAVD88 m = 0.518 (+/-): 0.106 meter

# oyster_dat_full <- oyster_dat_full %>%
#   mutate(elevation = ifelse(treatment_full == "bare", 0.493,
#                             ifelse(treatment_full == "rockweed", 0.518, NA))) %>%
#   mutate(mllw_m = mllw_ft * 0.3048,
#          submersion = ifelse(elevation > mllw_m, "out of water", "submerged"))

# Create minute of the year
oyster_dat_full <- oyster_dat_full %>%
  mutate(doy = yday(minute_floor),
         hour = hour(minute_floor),
         minute = minute(minute_floor))

oyster_dat_full <- oyster_dat_full %>%
  mutate(moy = (doy-1)*1440 + (hour*60) + minute)

# Sine transform moy
oyster_dat_full <- oyster_dat_full %>%
  mutate(converted_moy = moy * (2*pi)/527039)

# 527039 minutes per year during a leap year...

# "2 * pi * subperiod_index / subperiods_per_period" 

# 0 degrees is due north. We hypothesize that moss grows on the north side of trees, so we want moss growth at 0 degrees (north) to equal 1, and moss growth on southern sides to equal -1.
# 0 degrees should be January...and since we expect oysters to be more active when it's warmer (middle of year), 1 should be at 90 degrees.

# If we needed a phase shift, we would follow this logic below
# So we need to either cosine transform or a phase shift of pi/2
# shifted_orientations <- converted_orientations + (pi/2)

# Now use sin function to transform
oyster_dat_full <- oyster_dat_full %>%
  mutate(transformed_moy = sin(converted_moy))

# Save data
# Save file
oyster_dat_full$minute_floor <- format(oyster_dat_full$minute_floor, format = "%Y-%m-%d %H:%M:%S")

filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis", paste0("full_dataset.csv"))

oyster_dat_full %>%
  write_csv(file = filename)






