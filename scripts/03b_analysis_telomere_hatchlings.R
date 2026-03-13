###
###
### title: How do rainfall and help impact telomere dynamics during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of RTL at hatching - Results 3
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
data <- read.csv(file = './data/clean/03b_telomere_data_hatchlings.csv')
head(data)
range(data$age)
mean(data$age)
nrow(data)
length(unique(data$ind_id))

#####

##
##
##### Model 1: telomere length at (or soon after) hatching #####
##
##

model_RTL_7 <- lmer(
  RTL ~
    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    age +

    # controlling predictors
    scale(SAMPLE.STORAGE.DURATION.DAYS) +
    Hatched +
    SEX +

    (1 | PCR.PLATE) +
    (1 | season) +
    (1 | clutch_id) +
    (1 | group_id) +
    (1 | mother_id),
  data = data
)
summary(model_RTL_7)

## effect of the interaction betwenen rainfall and helper number
drop1(
  update(model_RTL_7, . ~ . + scale(pre_rainfall):helperNumber),
  test = 'Chisq'
)

## table of results
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    age = "age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Sex'
  ),
  model_test = model_RTL_7,
  test = 'Chisq'
) -> table_7

gtsave(data = table_7, filename = './tables/Table_7.html')

#####

##
##
##### Model 2: telomere length at (or soon after) hatching including egg volume #####
##
##
data_egg <- data |> filter(!is.na(mean_eggs_vol))

model_RTL_7_egg <- lmer(
  RTL ~
    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    age +
    scale(mean_eggs_vol) +

    # controlling predictors
    scale(SAMPLE.STORAGE.DURATION.DAYS) +
    Hatched +
    SEX +

    (1 | PCR.PLATE) +
    (1 | season) +
    (1 | clutch_id) +
    (1 | group_id) +
    (1 | mother_id),
  data = data_egg
)

summary(model_RTL_7_egg)

## table of results
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    age = "Age (days)",
    `scale(mean_eggs_vol)` = 'Mean egg volume (mm\u00B3)',
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Sex'
  ),
  model_test = model_RTL_7_egg,
  test = 'Chisq'
) -> table_s4

gtsave(data = table_s4, filename = './tables/Table_S4.html')

# END
