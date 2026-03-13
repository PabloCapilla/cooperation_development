###
###
### title: How do rainfall and help impact telomere dynamics during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of RTL of fledglings - Results 3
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
data <- read.csv(file = './data/clean/03c_telomere_data_fledglings.csv')
range(data$age)
mean(data$age)
nrow(data)
length(unique(data$ind_id))

#####

##
##
##### Model 1: telomere length at fledging #####
##
##

model_RTL_fg <- lmer(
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
summary(model_RTL_fg)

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
  model_test = model_RTL_fg,
  test = 'Chisq'
) -> table_8

gtsave(data = table_8, filename = './tables/Table_8.html')

#####

## END
