# Create some figures here

# SET UP
rm(list=ls())
library(tidyverse)
library(data.table)
library(lubridate)

# # Read in hourly oyster data
# oyster_hourly_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/rockweed_hourly.csv")
# 
# # Read in daily oyster data
# oyster_daily_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/rockweed_daily.csv")
# 
# # Create plot for 
# ggplot(oyster_dat_hourly, aes(x = hour_floor_est, y = num_switch_event, color = treatment))+
#          geom_point()

# Create stand in temp figure
temp_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/temp_tide.csv")

temp_dat <- temp_dat %>%
  filter(!grepl("air", logger, ignore.case = T))

# fig_dat <- temp_dat %>%
#   filter(timestamp_est >= ymd_hms("2025-01-21 06:00:00") & timestamp_est <= ymd_hms("2025-01-23 21:00:00"))

fig_dat <- temp_dat %>%
  filter(timestamp_est >= ymd_hms("2025-12-21 07:30:00") & timestamp_est <= ymd_hms("2024-12-23 19:30:00"))


rect_dat <- fig_dat %>%
  select(sunrise_time, sunset_time)

rect_dat <- unique(rect_dat)

sub_dat <- fig_dat %>%
  filter(new_submerged == "submerged")
exp_dat <- fig_dat %>%
  filter(new_submerged == "exposed")

# Create 1 min dataset
# Linear interpolation
timeladder <- seq(from = min(sub_dat$timestamp_est), 
                  to = max(sub_dat$timestamp_est), 
                  by = "min")

timeladder_df <- data.frame(timestamp_est = rep(timeladder, times = 3),
                            logger = rep(c("JEL_bare", "JEL_rckwd", "JEL_subtid"), 
                                         each = length(timeladder)))

# join "timeladder" with original data
sub_dat_full <- full_join(timeladder_df, sub_dat, by = c("timestamp_est", "logger"))

# Create 1 min dataset
# Linear interpolation
timeladder <- seq(from = min(exp_dat$timestamp_est), 
                  to = max(exp_dat$timestamp_est), 
                  by = "min")

timeladder_df <- data.frame(timestamp_est = rep(timeladder, times = 3),
                            logger = rep(c("JEL_bare", "JEL_rckwd", "JEL_subtid"), 
                                         each = length(timeladder)))

# join "timeladder" with original data
exp_dat_full <- full_join(timeladder_df, exp_dat, by = c("timestamp_est", "logger"))


# 2025-01-21 6 AM to 2025-01-23 9 PM

# ggplot()+
#   geom_rect(data=rect_dat, inherit.aes=FALSE,
#             aes(xmin=sunrise_time,xmax=sunset_time,ymin=-Inf,ymax=Inf), alpha=0.2, fill = "#FFE863")+
#   geom_point(data = fig_dat, aes(x = timestamp_est, y = temp_c, shape = logger, color = new_submerged), size = 1)
# create figure theme
# ggplot theme
sel_theme <- function(){
  theme_classic() +
    theme(text = element_text(size = 14),
          axis.text.x = element_text(margin=margin(0.25,0.25,0.25,0.25, "cm"), 
                                     color = "black", size = 12),
          axis.text.y = element_text(margin=margin(0.25,0.25,0.25,0.25, "cm"), 
                                     color = "black", size = 12),
          axis.line.x = element_line(color="black", size = 0.5),
          axis.line.y = element_line(color="black", size = 0.5),
          axis.ticks = element_line(size = 0.5, color = "black"),
          axis.ticks.length = unit(0.25, "cm"))
          #aspect.ratio = 1)
}

pretty_dates(fig_dat$timestamp_est, 10)

ggplot()+
  geom_rect(data=rect_dat, inherit.aes=FALSE,
           aes(xmin=sunrise_time,xmax=sunset_time,ymin=-Inf,ymax=Inf), alpha=0.2, fill = "#FFE863")+
  geom_line(data = exp_dat_full, aes(x = (timestamp_est), y = temp_c, linetype = logger), color = "#F23B1B", na.rm= F)+
  geom_line(data = sub_dat_full, aes(x = (timestamp_est), y = temp_c, linetype = logger), color = "#1B66F2")+
  labs(x = "Timestamp", y = "Temperature (°C)", color = "Submergence")+
  scale_linetype_manual(name = "Location", labels = c("Intertidal (Bare)", "Intertidal (Rockweed)", "Subtidal"), values = c("longdash", "dotted", "solid"))+
  scale_x_datetime(breaks = pretty_dates(fig_dat$timestamp_est, 10), 
                   date_labels =  ("%b %d %H:%M")) +
  # scale_x_continuous(breaks = )+
  scale_y_continuous(breaks = c(-10, -5, 0, 5, 10, 15, 20))+
  # scale_color_manual(values = colors)
  sel_theme()+
  theme(axis.text.x=element_text(angle=60, hjust=1.1, vjust=1.2))

ggsave("temp_submergence.png", width = 10, height = 5, units = "in", dpi = 300)


# figure for oyster death ---------------
oyster_dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/rockweed_manual_clean_1min_2024-12-14_TO_2025-04-17.csv")

oyster_dat <- oyster_dat %>% 
  filter(oyster_id == 17)

oyster_dat <- oyster_dat %>%
  filter(minute_floor >= ymd_hms("2025-03-25 00:00:00") & minute_floor <= ymd_hms("2025-04-15 00:00:00"))

ggplot(data = oyster_dat, aes(x = minute_floor, y = mean_voltage))+
  geom_line()+
  labs(x = "Timestamp", y = "Amount open (volts)")+
  scale_x_datetime(breaks = pretty_dates(oyster_dat$minute_floor, 6), 
                   date_labels =  ("%b %d")) +
  sel_theme()


ggsave("oyster_death.png", width = 10, height = 5, units = "in", dpi = 300)


# Figure just to show valve movement ---- 
dat <- fread("~/Library/CloudStorage/OneDrive-USNH/Oyster Biosensor/0_InProgressExperiments/2024 JEL field/data/0_for analysis/full_dataset.csv")

dat <- dat %>%
  filter(oyster_id == 3)

dat <- dat %>%
  filter(minute_floor >= ymd_hms("2025-03-11 00:30:00") & minute_floor <= ymd_hms("2025-03-18 12:30:00"))


rect_dat <- dat %>%
  select(sunrise_time, sunset_time)

rect_dat <- unique(rect_dat)

sub_dat <- dat %>%
  filter(new_submerged == "submerged")

exp_dat <- dat %>%
  filter(new_submerged == "exposed")

# Create 1 min dataset
# Linear interpolation
timeladder <- seq(from = min(sub_dat$minute_floor), 
                  to = max(sub_dat$minute_floor), 
                  by = "min")

timeladder_df <- data.frame(minute_floor = timeladder)

# join "timeladder" with original data
sub_dat_full <- full_join(timeladder_df, sub_dat, by = c("minute_floor"))

# Create 1 min dataset
# Linear interpolation
timeladder <- seq(from = min(exp_dat$minute_floor), 
                  to = max(exp_dat$minute_floor), 
                  by = "min")

timeladder_df <- data.frame(minute_floor = timeladder)

# join "timeladder" with original data
exp_dat_full <- full_join(timeladder_df, exp_dat, by = c("minute_floor"))

ggplot()+
  geom_rect(data=rect_dat, inherit.aes=FALSE,
            aes(xmin=sunrise_time,xmax=sunset_time,ymin=-Inf,ymax=Inf), alpha=0.2, fill = "#FFE863")+
  geom_line(data = exp_dat_full, aes(x = (minute_floor), y = mean_voltage), color = "#F23B1B")+
  geom_line(data = sub_dat_full, aes(x = (minute_floor), y = mean_voltage), color = "#1B66F2")+
  labs(x = "Timestamp", y = "Amount open (volts)")+
  scale_x_datetime(breaks = pretty_dates(dat$minute_floor, 6),
                   date_labels =  ("%b %d %H:%M")) +
  # scale_y_continuous(breaks = c(2.05, 2.1, 2.15, 2.2, 2.25, 2.3, 2.35))+
  # scale_color_manual(name = "Submergence", labels = c("Exposed", "Submerged"), 
  #                    values = c("#F23B1B", "#1B66F2"))+
  sel_theme()

ggsave("oyster_movement.png", width = 10, height = 5, units = "in", dpi = 300)

