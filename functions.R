# Functions that I use for biosensors
library(tidyverse)

# -------------- RLE FUNCTION ---------------------
# Get RLE of `submerged` column in temp_dat_new
## DESCRIBE IT BETTER....---------

# Function args:
# df (data.frame) = your dataframe
# "status_colname" (string) = column name that contains binary statuses
# "status_select" (string) = status that you want to eliminate erroneous runs of
#  min_threshold (numeric) = minimum number of expected values for that status. 
# Any runs of the selected status that are shorter than the threshold (< min_threshold) 
# will be converted to the other status. For example, I am saying the min expected 
# number of "submerged" values is 12 = 3 hours. If a datapoint has been coded as 
# submerged, I would at least expect it to be submerged for 3 hours. If any datapoint is         # part of a shorter series of "submerged" codes, it is likely an erroneous assignment.
# "drop" (string) = "first", "last", NULL
# Drop first if timeseries happens to fall on a weird time and the first status is short
# Drop last is for if it happens at the end of the timeseries
# Return:
# df with "new_status" column

rle_status <- function(df, status_colname, status_select, min_threshold, drop){
  og_df <- df 
  
  # Get run length encoding of the status column
  runs <- rle(df[[status_colname]])
  # Convert list to df
  runs <- data.frame(status = runs$values, length = runs$lengths)
  
  # Make a numeric for submergence
  df$status_numeric <- ifelse(df[[status_colname]] == status_select, 1, 0)
  # See where status changes
  df$change <- c(diff(df$status_numeric),0)
  # Change rows is the row where the status ends
  runs$change_rows <- c(which(df$change != 0), NA)
  
  # Diffs represent status of (n+1) being different from (n)
  # A diff of 1 means the logger changed from exposed to submerged
  # A diff of -1 means the logger changed from submerged to exposed
  # When change != 0, it coincides with the end of a status (not the beginning of a new status)
  
  # Flag is TRUE if the status needs to be flipped
  # how many minutes is it reasonable for the logger to be submerged at minimum? like 3 hours? 
  # 3 hours = 3*60 min = 180 min
  runs$flag <- ifelse(runs$length < min_threshold & runs$status == status_select, T, F)
  
  # Create new col for corrected oyster status
  df$new_status <- df[[status_colname]]
  
  # Get runs of T only
  runs_fix <- runs %>% dplyr::filter(flag)
  if (missing(drop)) {
  } else if(drop == "first"){
    runs_fix <- runs_fix[-1,]
  } else if(drop == "last"){
    runs_fix <- runs_fix[-nrow(runs_fix),]
  }
  
  # If change_rows is NA, set it to be the last row in the df
  runs_fix$change_rows <- ifelse(is.na(runs_fix$change_rows), nrow(df), runs_fix$change_rows)
  
  # Get other status option
  status_options <- unique(df[[status_colname]])
  other_status <- status_options[status_options != status_select]
  
  # Change status for runs of T flags
  if(nrow(runs_fix > 0)){
    for(m in 1:nrow(runs_fix)){
      # Get first row of issues
      first_row <- runs_fix$change_rows[m]-runs_fix$length[m]+1
      
      # Get last row of issues
      last_row <- runs_fix$change_rows[m]
      
      # From first row to last row, change status to the one before the first row
      df$new_status[(first_row:last_row)] <- other_status
    }
    return(df)
  } else{
    (warning("no runs of selected status below minimum threshold, returning original dataframe"))
    return(og_df)
  }
}


# --- LINEAR INTERP FUNCTION -----
# Write linear interpolation function to change data to X interval and interpolate data
# df = data frame
# timestamp_col (string) = name of timestamp col
# interval = "1 min" or "1 hour" or "1 sec" 
# col_names (string) = vector of column names that you want to linear interpolate

linear_interp <- function(df, timestamp_col, interval, col_names){
  library(zoo)
  
  # Create full timeseries that you want
  timeladder <- seq(from = min(df[[timestamp_col]]), 
                    to = max(df[[timestamp_col]]), 
                    by = interval)
  
  # Set name of column
  timeladder_df <- data.frame(timestamp_est = timeladder)
  names(timeladder_df) <- timestamp_col
  
  # join "timeladder" with original data
  df_full <- full_join(timeladder_df, df, by = timestamp_col)
  
  # uhhh rewrite this to work with a vector of colnames
  for(n in 1:length(col_names)){
   temp <- col_names[n]
    df_full[[temp]] <- zoo::na.approx(df_full[[temp]])
  }
  return(df_full)
}


