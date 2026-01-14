###############################################################################
# Script: proposed model
#' Author: Dominik Jud
#'
#' Description: This code contains the proposed models of "Not all stress is the same: 
#' Variable associations between psychosocial stressors and urinary cortisol rhythms in a 
#' small-scale subsistence society".
#' 
#' Input:  stress_CORT, stress_quest
#' Output: m0, m1
###############################################################################

library(tidyverse)
library(brms)
library(knitr)

##############################################################################
#
############# loading data #############
#
##############################################################################

#loading the hormone data
stress_CORT <- read.csv("stress_CORT_cleaned.csv")
stress_CORT <- select(stress_CORT, PID, sample_nr, morning_sample, Community, gender, age, 
                      pregnant, censored_above, corCORT, corSD, hours_since_sunrise)

#standardize the age variable 
stress_CORT$age_z = scale(stress_CORT$age)

#exclude the pregnant idnividuals
stress_CORT <- stress_CORT %>% filter(pregnant == 0)

#loading the questionnaire data
stress_quest <- read.csv("stress_quest.csv")
stress_quest <- select(stress_quest, illness, health_recent, health_comparison,
                       food_insecurity_worry, food_insecurity_sleep_hungry,
                       food_insecurity_day_no_food, stress_sleep,
                       conflict_spouse, conflict_child, conflict_others, depts,
                       problems_compared,PID_int, Entrevistador)

#summing up the two new items FI and SC
stress_quest <- stress_quest %>%
  mutate(SC = coalesce(conflict_child, 0) + coalesce(conflict_spouse, 0))
stress_quest <- stress_quest %>%
  mutate(FI = coalesce(food_insecurity_worry, 0) + coalesce(food_insecurity_day_no_food, 0))

#adding the factor levels to the five items
stress_quest$health_comparison <- factor(stress_quest$health_comparison, levels = seq(1,3), ordered = TRUE)
stress_quest$FI <- factor(stress_quest$FI, levels = seq(2,10), ordered = TRUE)
stress_quest$SC <- factor(stress_quest$SC, levels = seq(2,10), ordered = TRUE)
stress_quest$stress_sleep <- factor(stress_quest$stress_sleep, levels = seq(1,5), ordered = TRUE)
stress_quest$food_insecurity_sleep_hungry <- factor(stress_quest$food_insecurity_sleep_hungry, 
                                                    levels = seq(1,5), ordered = TRUE)
stress_quest$depts <- as.factor(stress_quest$depts)

#joining the two data sets
stress_df <- stress_CORT %>%
  left_join(stress_quest, by = c("PID" = "PID_int"))

##############################################################################
#
############# model 0 #############
#
##############################################################################

# This model uses the anthropometric data collected during the fieldwork as fixed effects 
# as well as the PID variable as a random effect. 
# It is the simplest model and serves as a baseline for comparison with the subsequent models. 
# In order to capture the individual levels of cortisol as well as the diurnal decrease, 
# both random intercepts and random slopes are allowed for each participant.

#set priors 
rp = c(prior("normal(0,100)", class = "Intercept"),
       prior("normal(0,2)", class = "b"),
       prior("exponential(2)", class = "sd"), 
       prior("lkj(2)", class = "cor"), 
       prior("exponential(2)", class = "sigma"))

#model formula 
m0 = bf(corCORT| cens(censored_above) ~ 1 + hours_since_sunrise + age_z + gender +
          hours_since_sunrise*age_z*gender +
          Community + (1+hours_since_sunrise|PID)) + lognormal() 

#run model
bm0 = brm(formula = m0, data = stress_CORT,
          prior = rp, cores = 4, chains = 4)

#calculate the ICCs using the posterior of the model
post_m0<- as_draws_df(bm0)

icc_PID_intercept<- (post_m0$sd_PID__Intercept)^2/((post_m0$sd_PID__Intercept)^2+
                                                     (post_m0$sd_PID__hours_since_sunrise)^2+
                                                     (post_m0$sigma)^2)
mean(icc_PID_intercept) 
sd(icc_PID_intercept) 
hist(icc_PID_intercept)

icc_PID_slope<- (post_m0$sd_PID__hours_since_sunrise)^2/((post_m0$sd_PID__Intercept)^2+
                                                           (post_m0$sd_PID__hours_since_sunrise)^2+
                                                           (post_m0$sigma)^2)
mean(icc_PID_slope) 
sd(icc_PID_slope)
hist(icc_PID_slope)

##############################################################################
#
############# model 1 #############
#
##############################################################################

#In this model we also include the data collected with the stress questionnaire.

#set priors
rp_1 = c(prior("normal(0,100)", class = "Intercept", resp = "corCORT"),
         prior("normal(0,2)", class = "b", resp = "corCORT",),
         prior("exponential(2)", class = "sd", resp = "corCORT",),  
         prior("lkj(2)", class = "cor"),
         prior("exponential(2)", class = "sigma", resp = "corCORT"),
         
         prior("normal(0,2)", class = "Intercept", resp = "stresssleep"),
         prior("normal(0,2)", class = "b", resp = "stresssleep",),
         prior("exponential(2)", class = "sd", resp = "stresssleep"),
         
         prior("normal(0,2)", class = "Intercept", resp = "SC"),
         prior("normal(0,2)", class = "b", resp = "SC",),
         prior("exponential(2)", class = "sd", resp = "SC",),
         
         prior("normal(0,2)", class = "Intercept", resp = "FI"),
         prior("normal(0,2)", class = "b", resp = "FI",),
         prior("exponential(2)", class = "sd", resp = "FI"),
         
         prior("normal(0,2)", class = "Intercept", resp = "foodinsecuritysleephungry"),
         prior("normal(0,2)", class = "b", resp = "foodinsecuritysleephungry",),
         prior("exponential(2)", class = "sd", resp = "foodinsecuritysleephungry"),
         
         prior("normal(0,2)", class = "Intercept", resp = "healthcomparison"),
         prior("normal(0,2)", class = "b", resp = "healthcomparison",),
         prior("exponential(2)", class = "sd", resp = "healthcomparison"),
         
         prior("normal(0,2)", class = "Intercept", resp = "depts"),
         prior("normal(0,2)", class = "b", resp = "depts",),
         prior("exponential(2)", class = "sd", resp = "depts"))

#model formula
m0 = bf(corCORT| cens(censored_above) ~ 1 + hours_since_sunrise + age_z + female + 
  Community + (1+hours_since_sunrise|c|PID)) + lognormal() 

mb1 = bf(stress_sleep ~ age_z + female + Community + (1|c|PID) + (1|Entrevistador)) + cumulative() 

mb2 = bf(SC ~ age_z + female + Community + (1|c|PID) + (1|Entrevistador)) + cumulative() 

mb3 = bf(FI ~ age_z + female + Community + (1|c|PID) + (1|Entrevistador)) + cumulative() 

mb4 = bf(food_insecurity_sleep_hungry ~ age_z + female + Community + (1|c|PID) +
           (1|Entrevistador)) + cumulative() 

mb5 = bf(health_comparison ~ age_z + female + Community + (1|c|PID) +
           (1|Entrevistador)) + cumulative() 

mb6 = bf(depts ~ age_z + female + Community + (1|c|PID) +
           (1|Entrevistador)) + bernoulli() 

#run model
bm1 = brm(formula = m0 + mb1 + mb2 + mb3 + mb4 + mb5 + mb6 + set_rescor(FALSE), data = stress_df, prior = rp_1,
          cores = 4, chains = 4, iter = 4000, seed=9, control = list(adapt_delta = 0.99, max_treedepth = 20)) 



