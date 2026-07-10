# Script goals:
# Read in JEL data, fix timestamps, and aggregate data to a larger time bin

# Notes:
# I download data weekly (sort of) so all individual files need to be read, joined, and cleaned.
# This is a semi-manual process because the Arduino time is not always accurate.
# Unixtime in successive rows of data should increase as row number increases but this is not always the case; sometimes the Arduino goes back in time (erroneously) and needs to be corrected in R.
# Usually this can just be fixed by looking back at the previous row of data and adding 15s (or whatever the set data interval was)

# Selina Cheng
# Created 2025-09-17
# Last modified 2026-07-10
# Modified from Github oyster biosensors repo/ JEL rockweed 2024-2025/a0_combine_data.R
# --------- SET UP ------------
rm(list = ls())

# Load libraries
library(tidyverse)
library(data.table)
library(lubridate)

# Create a mean function that has na.rm set to TRUE
mean_rm <- function(x){mean(x, na.rm = T)}

# Set the directory where your data files will be stored
raw_dir <- "~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data"

# ----------- SET UP DIRECTORIES ----------------
# Source directory for raw sensor data
# This is a child folder of the raw_dir folder
# This is the folder where you store your raw data
source_dir <- file.path(raw_dir, "0_raw sensor data")

# Output directory for combined data
# This is a child folder of the raw_dir folder
# This will be a folder where you want to store your semi-processed data
output_dir <- file.path(raw_dir, "2_initial combine")

# ---------- READ IN DATA ----------------
# Get your list of datafiles
logger_list <- list.files(source_dir, pattern = NULL, full.names = T)

# Add row ID to each row. If you plot row ID against unixtime it should be a straight line.
# Also add filename for origin of data
dat_list <- vector(mode = "list", length = length(logger_list))
for(n in 1:length(logger_list)){
  temp_dat <- fread(logger_list[n], fill = T)
  temp_dat$row_id <- row.names(temp_dat)
  temp_dat$filename <- basename(logger_list[n])
  # You can add the logger name here if you want
  # temp_dat$logger <- ifelse(group == "log4", "hall_log_04", "hall_log_06")
  dat_list[[n]] <- temp_dat
}
dat <- rbindlist(dat_list, fill = T)

# Save data to look at timestamps in JMP (plot row ID against unixtime to visually detect backwards moving timestamps)
# write.csv(dat,
#           file = "examine_timestamps.csv",
#           row.names = F)

# ---------- MANIPULATE COLUMNS ----------
# Change first colname
names(dat)[1] <- "unixtime"

# Remove extra columns
dat <- dat %>%
  select(-any_of(c("BoxTemp", "B-Volts")), -contains("V2"))

# --------- QAQC TIMESTAMPS --------------
# Are there any duplicated timestamps?
which(duplicated(dat$unixtime))

# Look for any backwards-moving timestamps
# Create differences between times
dat$diffs <- diff(c(dat$unixtime[1]-1,dat$unixtime))

# Are any times going backwards?
which(dat$diffs < 0)

# Manually view times where data is going backwards 
# This is just for peace of mind and figuring out what errors are in your times
# So here, I subset my data to look at the rows surrounding the backwards time jump
test <- dat[87430:87440,]

# To adjust backwards time jumps that span 1 hour:
# Add one hour to timestamps from 18115 (or whatever row it starts being backwards) onwards
# dat$unixtime[18115:nrow(dat)] <- dat$unixtime[18115:nrow(dat)] + 3600

# Recreate diffs to check that we resolved the issue
dat$diffs <- diff(c(dat$unixtime[1]-1, dat$unixtime))
which(dat$diffs < 0)

# Also view times if time skips forward by a ton?
which(dat$diffs > 1000)

# View times where data timeskips
test <- dat[11440:11450,]

# Resolve all other time issues before running this code:
# Most time jumps backwards are just 15s backwards. To change these:
# If diffs are less than 0, look back at the previous timestamp and add 15 seconds
dat <- dat %>%
  mutate(unixtime = ifelse(diffs < 0, lag(unixtime) + 15, unixtime))

# Recreate diffs and see if any times are going backwards. Did we fix it?
dat$diffs <- diff(c(dat$unixtime[1]-1,dat$unixtime))
which(dat$diffs < 0) # Yes

# Look at timestamps again if you want
# write.csv(dat,
#           file = "examine_timestamps.csv",
#           row.names = F)

# Create timestamp_est
dat$timestamp_est <- as.POSIXct(dat$unixtime, origin = "1970-01-01", tz = "EST")

# Are there any duplicated timestamps?
which(duplicated(dat$timestamp_est))

# Remove diffs column
dat <- dat %>%
  select(-any_of(c("diffs")))

# ----------- PIVOT -----------------
# Pivot longer
dat_pivot <- pivot_longer(dat, cols = names(dat)[grepl("-", names(dat))], 
                          names_to = "vars", values_to = "value")

dat_pivot$vars <- gsub("-", "", dat_pivot$vars)

# --------- ADD SCHEMA ---------------
# Read in schema dat
# The schema is the data sheet from when you first set up the biosensors that tells you which oysters correspond to which ports.
schema_dat <- fread(list.files(raw_dir, pattern = "revised_oyster_schema", full.name = T))

# Combine schema with data
# Join with pivoted data
combined_dat <- left_join(dat_pivot, schema_dat, 
                          join_by(vars == port, logger == logger))

# Remove where oyster_id is NA
combined_dat <- combined_dat %>%
  filter(!is.na(oyster_id))

# -------- SAVE RAW DATA ------
# Create another copy of the df for safekeeping....
combined_dat_step2 <- combined_dat

# Create timestamp utc
combined_dat_step2$timestamp_utc <- as.POSIXct(combined_dat_step2$unixtime, origin = "1970-01-01", 
                                               tz = "UTC")

# Reformat dates as character so they save nice for JMP
# I had an issue where if I just saved timestamps as POSIXct variables, the actual text in the file would drop midnight times (00:00:00). So, for example, 2026-07-10 00:00:00 would just look like 2026-07-10. 
combined_dat_step2$timestamp_utc <- format(combined_dat_step2$timestamp_utc, 
                                           format = "%Y-%m-%d %H:%M:%S")
combined_dat_step2$timestamp_est <- format(combined_dat_step2$timestamp_est, 
                                           format = "%Y-%m-%d %H:%M:%S")

# Are there any timestamps where midnight time is missing? No? Good
sum(!grepl("....-..-.. ..:..:..", combined_dat_step2$timestamp_est))

# Get latest date
latest_time <- (max(combined_dat_step2$timestamp_est))
latest_time <- gsub(":", "", latest_time)

# Write
write.csv(combined_dat_step2, 
          file = file.path(output_dir, paste0("combined_", latest_time, ".csv")),
          row.names = F)

rm(combined_dat_step2)

## --- AGGREGATE TO LARGER TIME STEP AND SAVE -----
# Make another output directory for 15 minute data
output_dir2 <- "~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data/3b_15min combine"

# Filter data (removing values greater than > 2.5, keeping values < 2.5)
combined_dat_15 <- combined_dat %>%
  filter(value < 2.5)

# Average data to 15 min
# Round timestamps to average oyster gape data
combined_dat_15 <- combined_dat_15 %>%
  # Create new column for minute flooring
  mutate(timestamp_est = ceiling_date(timestamp_est, "15 minutes"))

# Create a 15-min rounded dataset
start <- Sys.time()
combined_dat_15 <- combined_dat_15 %>%
  group_by(timestamp_est, oyster_id, vars,
           tidal_zone, treatment, sensor, logger) %>%
  summarise(mean_voltage = mean_rm(value),
            baseline = unique(baseline)[1])
end <- Sys.time()
end-start

# Are there duplicated combinations of oyster_id and minute_floor_est?
test <- combined_dat_15 %>% 
  ungroup() %>% 
  select(timestamp_est, oyster_id)

test2 <- distinct(test)

print(all.equal(test, test2))
# test and test2 should be equal.

# Reformat times
combined_dat_15$timestamp_est <- format(combined_dat_15$timestamp_est, 
                                        format = "%Y-%m-%d %H:%M:%S") 

# Are there any timestamps where midnight time is missing? No? Good
print(sum(!grepl("....-..-.. ..:..:..", combined_dat_15$timestamp_est)))

# Get earliest date
earliest_time <- (min(combined_dat_15$timestamp_est))
earliest_time <- gsub(":", "", earliest_time)

# Get latest date
latest_time <- (max(combined_dat_15$timestamp_est))
latest_time <- gsub(":", "", latest_time)

# Write
write.csv(combined_dat_15,
          file = file.path(output_dir2, paste0("15min_combined_", earliest_time, " to ", latest_time, ".csv")),
          row.names = F)
