# Ok, get tide data....
library(ggplot2)
library(tidyverse)
library(climate)
library(lubridate)
library(zoo)
rm(list=ls())
# source("tideheightfindR.R")
# source("tide_height_pickR.R")

# ------ SET UP HOBO WL DATA -------
#only read in columns 1-4
wp <- read.csv(
  "~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/adams_field_waterpressure.csv",
  col.names = c(
    "id",
    "datetime",
    "temp",
    "pressure",
    "status",
    "Button Down",
    "Button Up",
    "Host Connected",
    "End of File"
  ),
  na.strings = c("", "NA"),
)

# Format times
wp$datetime <- as.POSIXct(wp$datetime, format = "%m/%d/%Y %H:%M:%S", tz = "America/New_York")
wp$datetime <- round_date(wp$datetime, "min") #round to the minute
wp <- wp[, 1:4]

# TZ of logger is EDT
names(wp)[2] <- "timestamp_edt"

# TZ of NOAA data is LST/LDT
# ------ NORMALIZE PRESSURE ------
pwm_pressure <- meteo_noaa_hourly("726055-04743", year = 2025, fm12 = F) |>
  dplyr::filter(date >= "2025-05-14" & date <= "2025-06-12") |>
  select(date, slp) |>
  mutate(slp = slp / 10) #convert to kPa

wp <- wp |>
  left_join(pwm_pressure, by = c("timestamp_edt" = "date")) |>
  mutate(slp = na.approx(slp, na.rm = FALSE)) |>
  mutate(normal_pressure = pressure - slp) |>
  mutate(site = "Adams Point MHW") #add site name

#recorded intertidallogger pressure plus Pease airport pressure
ggplot() +
  geom_line(data = wp, aes(x = timestamp_edt, y = pressure)) +
  geom_line(data = pwm_pressure, aes(x = date, y = slp), color = "red")

#normal pressure is the difference between the intertidallogger pressure and the Pease airport pressure
ggplot() +
  geom_line(data = wp, aes(x = timestamp_edt, y = normal_pressure)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "blue")

## ------  Smooth Data-----
# Step 1: Smooth the signal (important for derivative clarity)
wp <- wp %>%
  arrange(timestamp_edt) %>%
  mutate(
    smooth_np = zoo::rollmean(
      normal_pressure,
      k = 7,
      fill = NA,
      align = "center"
    )
  )

# Step 2: Calculate the first derivative
wp <- wp %>%
  mutate(
    deriv = c(NA, diff(smooth_np)),
    sign_deriv = sign(deriv),
    point_id = row_number()
  )

# Step 3: Detect derivative sign changes (potential events)
wp <- wp %>%
  mutate(
    sign_change = sign_deriv != lag(sign_deriv, default = first(sign_deriv))
  )

# ------ Find timediff between dover pt and JEL using High Tides ----- 
# Let's try something different from what Drew did..
# Identify points where its high tide
wp <- wp %>%
  mutate(flag = ifelse(sign_change == T & smooth_np > 5, T, F))

flag <- wp %>%
  filter(flag)

ggplot() +
  geom_line(data = wp, aes(x = timestamp_edt, y = smooth_np)) +
  geom_point(data = flag, aes(x = timestamp_edt, y = smooth_np),
    color = "red",
    size = 2
  )

# Compare to dover point high tides
doverpt_tides <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/doverpt_tides_2025-05.txt", skip = 20)

names(doverpt_tides) <- c("Date","Day",	"Time",	"Pred",	"High-Low")

doverpt_tides <- doverpt_tides %>%
  mutate(timestamp_doverpt_edt  = paste0(Date," ", Time),
         timestamp_doverpt_edt = ymd_hm(timestamp_doverpt_edt, tz = "America/New_York"))

doverpt_hightides <- doverpt_tides %>% 
  filter(`High-Low` == "H") %>%
  mutate(timestamp_12hr = round_date(timestamp_doverpt_edt, "12 hours"))

flag2 <- flag %>%
  select(timestamp_edt, normal_pressure, smooth_np) %>%
  rename(timestamp_flag_edt = "timestamp_edt") %>%
  mutate(timestamp_12hr = round_date(timestamp_flag_edt, "12 hours"))

flag2 <- flag2 %>%
  group_by(timestamp_12hr) %>%
  mutate(high_tide = max(smooth_np)) %>%
  filter(smooth_np == high_tide)

# Uh...let's just manually modify some things to make them align because I don't have the brainpower rn to do it in a smart way
# Remove row 9 of flag2
flag2 <- flag2[-9,]
# Set new row 9 of flag 2 to be 2025-05-18 12:00:00
flag2$timestamp_12hr[9] <- ymd_hms("2025-05-18 12:00:00", tz = "America/New_York")
# And also set new row 10 of flag 2 to be 2025-05-19 00:00:00
flag2$timestamp_12hr[10] <- ymd_hms("2025-05-19 00:00:00", tz = "America/New_York")
# Drop row 36
flag2 <- flag2[-36,]

tz(doverpt_hightides$timestamp_12hr) <- "America/New_York"

# Join doverpt high tides and flag high tides
comparison_tides <- left_join(flag2, doverpt_hightides, by = "timestamp_12hr")

comparison_tides <- comparison_tides %>%
  select(timestamp_12hr, Pred, timestamp_doverpt_edt, timestamp_flag_edt, smooth_np)

comparison_tides <- comparison_tides %>%
  mutate(time_diff = timestamp_flag_edt - timestamp_doverpt_edt)

# Average timediff
mean(comparison_tides$time_diff)
sd(comparison_tides$time_diff)
range(comparison_tides$time_diff)

# ---- Time diff of 38.47273 min between dover point and JEL.----- 
# JEL is 38.47273 min BEHIND dover pt. (add 38.5 to the times)
# 38.5 min 
# I wish I could bold this haha.

# --- Add time diff to dover pt data --- 
# Now...load dover pt tide data for the entire month I was gone
doverpt_tides_15min <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/selinatide.csv")

names(doverpt_tides_15min) <- c("sites", "date", "time_tz", "mllw_ft")

doverpt_tides_15min$tz <- substr(doverpt_tides_15min$time_tz, nchar(doverpt_tides_15min$time_tz)-2, nchar(doverpt_tides_15min$time_tz))

doverpt_tides_15min$time <- substr(doverpt_tides_15min$time_tz, 1, nchar(doverpt_tides_15min$time_tz)-4)

doverpt_tides_15min <- doverpt_tides_15min %>%
  mutate(time = ifelse(nchar(time) < 8, paste0("0", time), time))

doverpt_tides_15min <- doverpt_tides_15min %>%
  mutate(timestamp = paste0(date, " ", time),
         timestamp = as.POSIXct(timestamp, format = "%Y-%m-%d %I:%M %p", 
                                tz = "EST"),
        timestamp_est = ifelse(tz == "EDT", timestamp-3600, timestamp))

doverpt_tides_15min$timestamp_est <- as.POSIXct(doverpt_tides_15min$timestamp_est,
                                            origin = "1970-01-01", tz = "EST")

# Create timestamp for JEL
doverpt_tides_15min <- doverpt_tides_15min %>%
  mutate(JEL_timestamp_est = timestamp_est + (38.5*60))

# Now plot tides
ggplot(data = doverpt_tides_15min %>% filter(month(timestamp_est) == 12))+
  geom_line(aes(x = timestamp_est, y = mllw_ft), color = "blue")+
  geom_line(aes(x = JEL_timestamp_est, y = mllw_ft), color = "red", alpha = 0.5)

doverpt_tides_15min <- doverpt_tides_15min %>%
  select(sites, date, time_tz, timestamp_est, JEL_timestamp_est, mllw_ft)

# Save data?
doverpt_tides_15min <- doverpt_tides_15min %>%
  mutate(timestamp_est = format(timestamp_est, format = "%Y-%m-%d %H:%M:%S"),
         JEL_timestamp_est = format(JEL_timestamp_est, format = "%Y-%m-%d %H:%M:%S"))

filename <- file.path("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis", paste0("tide_15min.csv"))

doverpt_tides_15min %>%
  write_csv(file = filename)

# # Drew looked for immersion and emersion events of the actual data logger in the data. 
# # Step 4: Filter sign changes by surrounding context
# # Define buffer window
# buffer <- 50
# 
# # Emersion candidates: must have ≥200 negative derivatives before
# emersion_candidates <- wp %>%
#   dplyr::filter(sign_change & sign_deriv == 1 & point_id > buffer) %>%
#   rowwise() %>%
#   mutate(
#     neg_before = sum(
#       wp$deriv[(point_id - buffer):(point_id - 1)] < 0,
#       na.rm = TRUE
#     )
#   ) %>%
#   dplyr::filter(neg_before == buffer)
# 
# # Immersion candidates: must have ≥200 positive derivatives after
# immersion_candidates <- wp %>%
#   dplyr::filter(sign_change & sign_deriv == -1 & point_id <= (n() - buffer)) %>%
#   rowwise() %>%
#   mutate(
#     pos_after = sum(
#       wp$deriv[(point_id + 1):(point_id + buffer)] > 0,
#       na.rm = TRUE
#     )
#   ) %>%
#   dplyr::filter(pos_after == buffer)
# 
# ggplot(wp, aes(x = timestamp_edt, y = smooth_np)) +
#   geom_line() +
#   geom_point(
#     data = emersion_candidates,
#     aes(x = timestamp_edt, y = smooth_np),
#     color = "red",
#     size = 2
#   ) +
#   geom_point(
#     data = immersion_candidates,
#     aes(x = timestamp_edt, y = smooth_np),
#     color = "blue",
#     size = 2
#   ) +
#   theme_minimal()
# 
# submergence_data_logger <- emersion_candidates %>%
#   select(timestamp_edt, smooth_np) %>%
#   rbind(
#     immersion_candidates %>%
#       select(timestamp_edt, smooth_np)
#   )

