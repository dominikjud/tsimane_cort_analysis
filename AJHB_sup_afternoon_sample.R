###############################################################################
# Script: afternoon_sample
#' Author: Dominik Jud
#'
#' Description: Here we analyze if the number of samples has an influence on the Cortisol slope 
#' we get the random slopes from m1 and subset the data to only those with at least 3 samples
#' we then compare this subset to the full data set and the other individuals 
#' 
#' Input:  m1, stress_df
#' Output: -
###############################################################################

library(tidyverse)
library(brms)

##############################################################################
#
############# loading data #############
#
##############################################################################

m0 <- readRDS("results/bm0.RDS")
stress_df <- read.csv("data/intermediate/merged_stress_CORT.csv")

##############################################################################
#
############# using nr of samples as criteria #############
#
##############################################################################

#groub individuals by PID and add number of of samples as a column
n_samples <- stress_df %>%
  group_by(PID) %>%
  summarise(n = n())

#extract random slopes from model
ranef_m0 <- as.data.frame(ranef(m0)$PID) %>%
  rownames_to_column(var = "PID") 

#add the mean slope -0.03 to each value of slope
ranef_m0 <- ranef_m0 %>%
  mutate(slope = slope + fixef(m0)["hours_since_sunrise", "Estimate"])

#add number of samples to random slopes
ranef_m0 <- left_join(ranef_m0, n_samples, by = "PID")

#compare the slopes of individuals with at least 3 samples to the rest
ranef_m0 <- ranef_m0 %>%
  mutate(sample_group = ifelse(n >= 3, "at least 3 samples", "less than 3 samples"))

#plot the slopes as two overlapping density plots
ggplot(ranef_m0, aes(x = slope, fill = sample_group)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of cortisol slopes by number of samples",
       x = "Cortisol slope",
       y = "Density",
       fill = "Sample group") +
  theme_minimal()

##############################################################################
#
############# using time as the cutoff #############
#
##############################################################################

#grouping by PID and add highest value of 'hours_since_sunrise' as a column
max_time <- stress_df %>%
  group_by(PID) %>%
  summarise(max_time = max(hours_since_waking, na.rm = TRUE))

#plot a density plot of the max time 
hist(max_time$max_time, breaks = 30,  xlab = "Sample Time (hours since waking)", main = "")

#add a variable called 'evening_sample' that is TRUE if max_time is greater than 10 hours
max_time <- max_time %>%
  mutate(last_sample = ifelse(max_time > 10, "afternoon", "noon"))

#add evening_sample to random slopes
ranef_m0 <- left_join(ranef_m0, max_time, by = "PID")

#plot the slopes as two overlapping density plots
evening_samples <- ggplot(ranef_m0, aes(x = slope, fill = last_sample)) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of cortisol slope",
       x = "Cortisol slope",
       y = "Density",
       fill = "Last Sample") +
  theme_minimal()
