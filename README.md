# oyster-biosensors

Repo for oyster biosensor-related code. 

The archive folder --- contains a number of scripts that are from pilot experiments and likely duplicate much of the existing code.

0_manual_combine_data.R --- This script helps you adjust time issues in the raw data. From this script, I usually save a version with the original time step and a version with time steps aggregated to 15 minutes (I save these outputs to their own separate folders). I typically run this script every couple of weeks.

1_combine_all.R --- This script combines all of your 15-min experimental data together into one data file for analysis.

I usually do another processing step here that does not happen in R. I manually remove erroneous points by looking at the data in JMP. I will make a tutorial for this.

2_assign_status.R --- After manually cleaning the data, this script assigns "open" or "closed" to the biosensor data. I typically then view the data with the codes in JMP to see if it looks correct.

example_functions.R --- some example code to transform / wrangle data and timestamps

functions.R --- This contains a giant function I wrote to modify errors in status assignment.