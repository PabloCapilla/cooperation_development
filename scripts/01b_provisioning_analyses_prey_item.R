###
###
### title: How do rainfall and help impact food delivery during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of proportion of large prey items - Results 1
###
###

##
##
##### libraries #####
##
##
library(dplyr)
library(lubridate)
library(ggplot2)
library(lme4)
library(marginaleffects)
library(usefulR)

#####

##
##
##### data and data summaries #####
##
##
data <- read.csv('./data/processed/1b_complete_prey_type.csv')
head(data)

#####

##
##
##### Model 1: including helper number x rainfall interaction #####
##
##

prov_model1 <- glmer(
  cbind(large_prey, n_feeds - large_prey) ~
    # interaction between rainfall and help
    scale(rainfall):numberHelpers +

    # main predictors of interest
    scale(rainfall) +
    numberHelpers +

    # controlling predictors
    ba_day +
    nestlings +
    (1 | group_id) +
    (1 | date) +
    (1 | season) +
    (1 | clutch_id),
  glmerControl(optimizer = "bobyqa"),
  family = "binomial",
  na.action = "na.fail",
  data = data
)
summary(prov_model1)

# check model residuals
model_residuals <- DHARMa::simulateResiduals(
  fittedModel = prov_model1,
  n = 1000
)
DHARMa::testResiduals(model_residuals) # all tests look fairly okay
performance::check_overdispersion(prov_model1) # not overdispersed

# Table of results for Model 1
table_results(
  label_list = list(
    `scale(rainfall)` = 'Developmental rainfall (mm)',
    numberHelpers = 'Helper number',
    `ba_day` = "Days after hatching of 1st egg",
    nestlings = 'Brood size'
  ),
  model_test = prov_model1,
  test = 'Chisq'
)

######

##
##
##### Model 2 : not including helper number x rainfall interaction#####
##
##
prov_model2 <- update(prov_model1, . ~ . - scale(rainfall):numberHelpers)
summary(prov_model2)

# Table of results for Model 2
table_results(
  label_list = list(
    `scale(rainfall)` = 'Developmental rainfall (mm)',
    numberHelpers = 'Helper number',
    `ba_day` = "Days after hatching of 1st egg",
    nestlings = 'Brood size'
  ),
  model_test = prov_model2,
  test = 'Chisq'
) -> table_2

gtsave(data = table_2, filename = './tables/Table_2.html')

#####

# END
