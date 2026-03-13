###
###
### title: How do rainfall and help impact growth during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of weight on day 7 to day 9 - Results 2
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
data <- read.csv('./data/clean/02a_mass_data79.csv')
data$X <- NULL
head(data)

nrow(data)
length(unique(data$clutch_id))
length(unique(data$mother_id))
length(unique(data$group_id))

#####

##
##
##### Initial visualisation of weight against age #####
##
##
ggplot(data = data, aes(x = as.factor(ns_age), y = Weight)) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    panel.grid = element_blank()
  ) +
  geom_boxplot(outliers = FALSE, fill = 'lightblue') +
  geom_point(
    size = 2.5,
    alpha = 0.25,
    position = position_jitter(width = 0.25)
  ) +
  labs(x = 'Age (days)', y = 'Nestling mass (g)')

#####

##
##
##### Model 1: mass day 7 to day 9 #####
##
##
model_weight <- lmer(
  Weight ~
    # interaction between rainfall and help
    scale(pre_rainfall):helperNumber +

    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    as.factor(ns_age) +

    # controlling predictors
    brood_size +
    #Sex +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = data
)
summary(model_weight)

# check model residuals
model_residuals <- DHARMa::simulateResiduals(
  fittedModel = model_weight,
  n = 500
)
DHARMa::testResiduals(model_weight) # all tests look fairly okay
performance::check_model(model_weight)

# Table of results for Model 1
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    `as.factor(ns_age)` = "Age (days)",
    brood_size = 'Brood size'
  ),
  model_test = model_weight,
  test = 'Chisq'
) -> table_4

gtsave(data = table_4, filename = './tables/Table_4.html')

#####

##
##
##### Visualisation of model predictions: effect of rainfall and help #####
##
##

# model predictions
pred <- predictions(
  model = model_weight,
  by = c('helperNumber', 'pre_rainfall'),
  newdata = datagrid(
    helperNumber = seq(0, max(data %>% pull(helperNumber)), 1),
    pre_rainfall = c(
      0,
      as.numeric(quantile(data$pre_rainfall[data$pre_rainfall != 0], 0.33)),
      as.numeric(quantile(data$pre_rainfall[data$pre_rainfall != 0], 0.66))
    )
  ),
  type = 'response',
  re.form = NA
)

# plot model predictions
ggplot(
  data = pred,
  aes(
    x = helperNumber,
    y = estimate,
    color = as.factor(pre_rainfall),
    fill = as.factor(pre_rainfall)
  )
) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    legend.position = 'top',
    panel.grid = element_blank()
  ) +
  scale_color_manual(
    values = c("#ef8a62", "#9ecae1", "#2166ac"),
    name = 'Rainfall (mm)'
  ) +
  scale_fill_manual(
    values = c("#ef8a62", "#9ecae1", "#2166ac"),
    name = 'Rainfall (mm)'
  ) +
  scale_x_continuous(breaks = c(0:9), labels = c(0:9)) +
  labs(
    x = 'Number of helpers',
    y = expression(atop('Mass on', 'day 7-9 \u00B1 SE (g)'))
  ) +
  geom_line(linewidth = 2.5) +
  geom_ribbon(
    aes(
      ymin = estimate - std.error,
      ymax = estimate + std.error,
      fill = as.factor(pre_rainfall)
    ),
    alpha = 0.15
  ) -> fig2

ggsave(
  filename = './plots/Figure_2.png',
  plot = fig2,
  device = 'png',
  width = 120,
  height = 100,
  units = 'mm'
)

#####

##
##
##### Model 2: analysis of neslting mass controling for egg volume #####
##
##

# dataset with egg volument information
df_eggs <- data[complete.cases(data$mean_eggs_vol), ]
nrow(df_eggs)
length(unique(df_eggs$clutch_id))

## model including egg volume
model_weight_egg <- lmer(
  Weight ~
    # interaction between rainfall and help
    scale(pre_rainfall):helperNumber +

    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    as.factor(ns_age) +

    # controlling predictors
    brood_size +
    scale(mean_eggs_vol) +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = df_eggs
)
summary(model_weight_egg)

# Table of results for Model 2
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    `as.factor(ns_age)` = "Age (days)",
    brood_size = 'Brood size',
    `scale(mean_eggs_vol)` = 'Egg volume (mm\u00B3)'
  ),
  model_test = model_weight_egg,
  test = 'Chisq'
) -> table_s1

gtsave(data = table_s1, filename = './tables/Table_S1.html')
