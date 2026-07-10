
# ---- code to standardize data ---------------
# This works for values that are normal (bigger values = open, smaller values = closed)
mutate(value_norm = (value - baseline)/(max(value) - baseline))

# This might standardize the values that are flipped? (small = open, big = closed)
mutate(value_norm = (1-(baseline-value))/(baseline - min(value)))

# ------ Code to create rolling mean ----------
library(data.table)
# Mean trim function smooths the mean even further, removing the upper and lower 25% of data (so it's taking the mean of the middle 50%)
# You can get rid of the trim or change the trim value
mean_trim <- function(x){mean(x, trim = 0.25, na.rm = T)}

setDT(dat)
# Let's say your rolling mean window is 2 hours
# 2 hours for a 15s dataset = 
# 120 min * 60 s / 4 =  1800 rows of data
dat[, max := frollapply(x = voltage, n = 1800, fill = NA, align = "center", FUN = mean_trim), by = oyster_id]

# --------- Code to average data to one minute ------ 
# Average data to 1 min
# Round timestamps to average oyster gape data
dat <- data() %>%
  # Create new column for minute flooring
  mutate(minute_floor = floor_date(timestamp_est, "minute"))
# minute_floor_unixtime = unixtime - (unixtime %% 60))

# Create a 1-min rounded dataset
dat_1min <- dat %>%
  # group_by all the id variables associated with your oysters
  group_by(minute_floor, oyster_id, vars,
           tidal_zone, treatment, sensor) %>%
  summarise(voltage_1min = mean(value, na.rm = T))


