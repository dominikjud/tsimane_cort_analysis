###############################################################################
# Script: inter_day_variance
#' Author: Dominik Jud
#'
#' Description: Here we use a subset of the Cortisol data with repeated days per individual
#' to analyze how much variance in the Cortisol slopes and intercepts is due to
#' differences between days within individuals compared to differences between individuals.
#' 
#' Input:  pms_CORT_data_clean
#' Output: -
###############################################################################

library(tidyverse)
library(brms)

#################################################################################################
#
#getting data
#
#################################################################################################

pms_CORT_data_clean <- read.csv("pms_CORT_clean")

#now we subset to only keep individuals with more than one day of data and at least two samples per day
pms_CORT_data_clean <- pms_CORT_data_clean %>%
  group_by(PID, date.x) %>%
  filter(n() >= 2) %>%
  ungroup() %>%
  group_by(PID) %>%
  filter(n_distinct(date.x) > 2) %>%
  ungroup()

#################################################################################################
#
# test the robustness of the intercept and slope over days
#
#################################################################################################

#we check for each PID how many different days we have
n_days <- pms_CORT_data_clean %>%
  group_by(PID) %>%
  summarise(n = n_distinct(date.x))

#now we add a new variable called 'day_nr' that gives each day a number for each PID
pms_CORT_data_clean <- pms_CORT_data_clean %>%
  group_by(PID) %>%
  arrange(date.x) %>%
  mutate(day_nr = as.numeric(factor(date.x))) %>%
  ungroup()

# we then fit a model with random intercepts and slopes for each day nested within PID
m_day <- brm(corCORT ~ hours_since_sunrise + (1 + hours_since_sunrise | PID/day_nr), 
             family = lognormal(),
             data = pms_CORT_data_clean, 
             cores = 4, 
             iter = 4000, 
             warmup = 1000, 
             control = list(adapt_delta = 0.95),
             seed = 123)


#################################################################################################
#
#predict new values using the model 
#
#################################################################################################


newdata <- expand.grid(
  PID = unique(m_day$data$PID),
  day_nr = 1:100,
  hours_since_sunrise = seq(0, 15, length.out = 100)
)


newdata$pr  = fitted(m_day, newdata, allow_new_levels = TRUE, re_formula = .~ + 
                       (1 + hours_since_sunrise | PID/day_nr))[,"Estimate"]

#rename the PIDs to P1 to P10
newdata$PID <- factor(newdata$PID, labels = paste0("P", 1:length(unique(newdata$PID))))

curve_plot <- ggplot(data = newdata, aes(x = hours_since_sunrise, y = pr, color = as.factor(day_nr))) +
  geom_point() + 
  geom_line(aes(group = day_nr)) +
  labs(x = "Time", y = "Predicted CORT", title = "") +
  theme_minimal() +
  theme(legend.position = "none") +
  facet_wrap(~ PID)

