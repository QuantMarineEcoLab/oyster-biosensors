# This script just combines all your 15-min combined data together at the end of the experiment

# --------- SET UP ------------
# Load libraries
library(tidyverse)
library(data.table)
library(lubridate)

mean_rm <- function(x){mean(x, na.rm=T)}

# Set source directory for all the data that you want to read in and combine together
source_dir <- "~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data/3b_15min combine"

# Set output directory for where you want to save your final data file
output_dir <- "~/Library/CloudStorage/OneDrive-USNH/QMEL/0_People/GradStudents/SelinaCheng/1_experiments/chapter 2/data/4_combined"

# Read in all files from your source folder that need to be combined
i <- list.files(source_dir, full.names=T)

# Read and combine 
dat_list <- vector(mode = "list", length = length(i))

for(n in 1:length(i)){
  temp_dat <- fread(i[n], fill = T)
  dat_list[[n]] <- temp_dat
}

dat <- rbindlist(dat_list)

# Deal with duplicate times and oyster_id (there were some 15-minute intervals that were spread across files)
test <- dat %>% 
  select(timestamp_est, oyster_id, vars, tidal_zone, treatment, sensor, logger)

test2 <- distinct(test)

# If test and test2 have a different number of rows, we have duplicate times + oyster id

# To deal with this, just average it out between duplicates
# Group by timestamp_est and oyster id
combined_dat <- dat %>%
  group_by(timestamp_est, oyster_id, vars,
           tidal_zone, treatment, sensor, logger) %>%
  summarise(mean_voltage = mean_rm(mean_voltage),
            baseline = unique(baseline)[1])

# Check for distinct groupings again
test <- combined_dat %>% 
  ungroup() %>%
  select(timestamp_est, oyster_id)

test2 <- distinct(test)

print(all.equal(test, test2))

# Should be all equal now.

# Reformat times
combined_dat$timestamp_est <- format(combined_dat$timestamp_est, format = "%Y-%m-%d %H:%M:%S") 

# Are there any timestamps where midnight time is missing? No? Good
sum(!grepl("....-..-.. ..:..:..", combined_dat$timestamp_est))

# Get earliest date
earliest_time <- (min(combined_dat$timestamp_est))
earliest_time <- gsub(":", "", earliest_time)

# Get latest date
latest_time <- (max(combined_dat$timestamp_est))
latest_time <- gsub(":", "", latest_time)

# Save
write.csv(combined_dat, 
          file = file.path(output_dir, paste0("full_combine_", earliest_time, " to ", latest_time, ".csv")),
          row.names = F)



