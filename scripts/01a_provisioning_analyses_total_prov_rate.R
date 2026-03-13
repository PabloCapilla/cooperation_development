###
###
### title: How do rainfall and help impact food delivery during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of total provisioning rates - Results 1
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

data <- read.csv('./data/clean/01a_total_prov.csv')
head(data)

nrow(data)
length(unique(data$clutch_id))
length(unique(data$season))
length(unique(data$group_id))
length(unique(data$date))

#####

##
##
##### Model 1: including helper number x rainfall interaction #####
##
##

# total provisioning rates with rainfall x help interaction
prov_model1 <- glmer(
  n_feeds ~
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
  family = 'poisson',
  control = glmerControl(optimizer = 'bobyqa'),
  offset = log(data$session_dur),
  data = data
)
summary(prov_model1)

# check model residuals
model_residuals <- DHARMa::simulateResiduals(fittedModel = prov_model1, n = 500)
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

# total provisioning rate not including the interaction between rainfall and help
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
) -> table_1

gtsave(data = table_1, filename = './tables/Table_1.html')

#####

##
##
##### Model 3: partitioning group size into delta and mean components #####
##
##

prov_model3 <- glmer(
  n_feeds ~
    # main predictors of interest
    scale(rainfall) +
    cent_numberHelpers +
    mean_numberHelpers +

    # controlling predictors
    ba_day +
    nestlings +
    (1 | group_id) +
    (1 | date) +
    (1 | season) +
    (1 | clutch_id),
  family = 'poisson',
  control = glmerControl(optimizer = 'bobyqa'),
  offset = log(data$session_dur),
  data = data
)
summary(prov_model3)

# Table of results for Model 3
table_results(
  label_list = list(
    `scale(rainfall)` = 'Developmental rainfall (mm)',
    cent_numberHelpers = 'delta helper number',
    mean_numberHelpers = 'mean helper number',
    `ba_day` = "Days after hatching of 1st egg",
    nestlings = 'Brood size'
  ),
  model_test = prov_model3,
  test = 'Chisq'
) -> table_3

gtsave(data = table_3, filename = './tables/Table_3.html')

#####

##
##
##### Visualisation of model predictions: effect of rainfall #####
##
##

# model predictions
pred <- predictions(
  model = prov_model2,
  by = c('rainfall'),
  newdata = datagrid(rainfall = seq(0, max(data %>% pull(rainfall)), 0.5)),
  type = 'response',
  re.form = NA
)

# plot model predictions
ggplot(data = pred, aes(x = rainfall, y = estimate)) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    legend.position = 'top',
    panel.grid = element_blank()
  ) +
  labs(
    x = expression(atop('Developmental', 'rainfall (mm)')),
    y = expression(atop('Total provisioning rate', '(feeds / hour) \u00B1 SE'))
  ) +
  geom_point(
    data = data,
    aes(x = rainfall, y = frate),
    size = 1.5,
    alpha = 0.85,
    shape = 21,
    color = 'white',
    fill = 'grey75'
  ) +
  geom_line(linewidth = 2.5, color = '#4575b4') +
  geom_ribbon(
    aes(ymin = estimate - std.error, ymax = estimate + std.error),
    fill = '#4575b4',
    alpha = 0.15
  ) -> fig1b

saveRDS(object = fig1b, file = './plots/Fig_1b.RDS')

#####

##
##
##### Visualisation of model predictions: effect of number of helpers #####

# model predictions
pred <- predictions(
  model = prov_model2,
  by = c('numberHelpers'),
  newdata = datagrid(
    numberHelpers = seq(0, max(data %>% pull(numberHelpers)), 1)
  ),
  type = 'response',
  re.form = NA
)

# plot model predictions
ggplot(
  data = pred,
  aes(x = numberHelpers, y = estimate)
) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    legend.position = 'top',
    panel.grid = element_blank()
  ) +
  labs(
    x = expression(atop('Number of helpers', '')),
    y = expression(atop('Total provisioning rate', '(feeds / hour) \u00B1 SE'))
  ) +
  geom_point(
    data = data,
    aes(x = numberHelpers, y = frate),
    position = position_jitter(width = 0.15),
    size = 1.5,
    alpha = 0.85,
    shape = 21,
    color = 'white',
    fill = 'grey75'
  ) +
  geom_line(linewidth = 2.5, color = '#4575b4') +
  geom_ribbon(
    aes(ymin = estimate - std.error, ymax = estimate + std.error),
    fill = '#4575b4',
    alpha = 0.15
  ) -> fig1a

saveRDS(object = fig1a, file = './plots/Fig_1a.RDS')

#####

# END
