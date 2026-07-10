# Read in WQ data and interpolate to match oyster data
# FYI WQ data ends on 2025-03-27 11:00:00

# Load libraries
library(data.table)
library(tidyverse)
library(lubridate)
library(readxl)

# Read in data
wq_dat <- read_excel("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/Great Bay Adams Pt winter sonde data 2024-2025.xlsx")

# Select columns
wq_dat <- wq_dat %>%
  select(-contains("Chl"), -contains("fDOM"), -contains("BGA"), -contains("Turb"))

# Filter out data
wq_dat <- wq_dat %>%
  filter(F_Depth != "<-3> [SCF]",
         F_pH != "<-3> (CCU)")

# Remove QAQC columns
wq_dat <- wq_dat %>%
  select(-contains("F_"))

# Rename columns
names(wq_dat) <- c("site", "timestamp_est", "depth", "do_pct", "do_mgl", "sal_ppt", "spcond_ms", "ph", "temp_c")

# Interpolate to every minute
# Linear interpolation
timeladder <- seq(from = min(wq_dat$timestamp_est), 
                  to = max(wq_dat$timestamp_est), 
                  by = "min")

timeladder_df <- data.frame(timestamp_est = timeladder)

# join "timeladder" with original data
wq_dat_1min <- full_join(timeladder_df, wq_dat, by = c("timestamp_est"))

# Set site
wq_dat_1min$site = unique(wq_dat$site)

# Linear interpolate between datapoints
wq_dat_1min <- wq_dat_1min %>%
  mutate(depth = zoo::na.approx(depth),
        do_pct = zoo::na.approx(do_pct),
         do_mgl = zoo::na.approx(do_mgl),
         sal_ppt = zoo::na.approx(sal_ppt),
        spcond_ms = zoo::na.approx(spcond_ms),
         ph = zoo::na.approx(ph),
        temp_c = zoo::na.approx(temp_c))

# Save data
# Save file
wq_dat_1min$timestamp_est <- format(wq_dat_1min$timestamp_est, format = "%Y-%m-%d %H:%M:%S")

filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis", paste0("wq_1min.csv"))

wq_dat_1min %>%
  write_csv(file = filename)






