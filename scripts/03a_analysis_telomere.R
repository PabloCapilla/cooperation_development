###
###
### title: How do rainfall and help impact telomere dynamics during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of RTL - Results 3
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
data <- read.csv(file = './data/clean/03a_telomere_data_repeated.csv')
head(data)

range(data$age)
#####

##
##
##### Initial visualisation of weight against age #####
##
##
delta_age_axis <- expression(
  paste("Offspring ", Delta, " age (days)", sep = "")
)

ggplot(data = data, aes(x = cent_age, y = RTL)) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    panel.grid = element_blank()
  ) +
  geom_point(size = 5, alpha = 0.5) +
  stat_smooth(method = 'lm', formula = y ~ poly(x, 2)) +
  labs(x = delta_age_axis, y = 'RTL')

#####

##
##
##### Model 1: within individual change in telomere length #####
##
##

model_RTL_1 <- lmer(
  RTL ~
    # interactions of interest
    cent_age:scale(pre_rainfall) +
    cent_age:helperNumber +

    #main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    cent_age +
    mean_age +

    # controlling predictors
    scale(SAMPLE.STORAGE.DURATION.DAYS) +
    Hatched +
    SEX +

    (1 | PCR.PLATE) +
    (1 | season) +
    (1 | clutch_id) +
    (1 | group_id) +
    (1 | ind_id) +
    (1 | mother_id),
  data = data
)

summary(model_RTL_1)
drop1(model_RTL_1, test = 'Chisq')
performance::check_model(model_RTL_1)

# Table of results for RTL Model 1
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    cent_age = "\u0394 age (days)",
    mean_age = "\u03bc age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Offspring Sex'
  ),
  model_test = model_RTL_1,
  test = 'Chisq'
)
######

##
##
##### Model 1: within individual change in telomere length #####
##
##
model_RTL_2 <- update(model_RTL_1, . ~ . - cent_age:scale(pre_rainfall))
summary(model_RTL_2)

## table of results
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    cent_age = "\u0394 age (days)",
    mean_age = "\u03bc age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Offspring Sex'
  ),
  model_test = model_RTL_2,
  test = 'Chisq'
) -> table_6

gtsave(data = table_6, filename = './tables/Table_6.html')

#####

##
##
##### Visualisation of model predictions: effect of delta age and helper number #####
##
##
length(data$helperNumber[data$helperNumber != 0]) # with helpers
length(data$helperNumber[data$helperNumber == 0]) # no helpers
# model predictions
pred <- predictions(
  model = model_RTL_2,
  by = c('cent_age', 'helperNumber'),
  newdata = datagrid(
    cent_age = seq(
      min(data %>% pull(cent_age)),
      max(data %>% pull(cent_age)),
      1
    ),
    helperNumber = c(
      0,
      as.numeric(quantile(data$helperNumber[data$helperNumber != 0], 0.50))
    )
  ),
  type = 'response',
  re.form = NA
)

# plot model predictions
data$below_above_gs <- ifelse(
  data$helperNumber == 0,
  0,
  as.numeric(quantile(data$helperNumber[data$helperNumber != 0], 0.50))
)

# plot model predictions
ggplot(
  data = pred,
  aes(
    x = cent_age,
    y = estimate,
    color = as.factor(helperNumber),
    fill = as.factor(helperNumber)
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
    values = c('#9970ab', '#5aae61'),
    name = 'Number of helpers'
  ) +
  scale_fill_manual(
    values = c('#9970ab', '#5aae61'),
    name = 'Number of helpers'
  ) +
  labs(x = delta_age_axis, y = 'RTL \u00B1 SE') +
  #geom_point(
  # data = data,
  # aes(
  #   x = cent_age,
  #   y = RTL,
  #   fill = as.factor(below_above_gs),
  #   color = as.factor(below_above_gs)
  # ),
  # size = 5,
  # alpha = 0.25
  #) +
  geom_line(linewidth = 2.5) +
  geom_ribbon(
    aes(
      ymin = estimate - std.error,
      ymax = estimate + std.error,
      fill = as.factor(helperNumber)
    ),
    alpha = 0.15
  ) -> fig3


ggsave(
  filename = './plots/Figure_3.png',
  plot = fig3,
  device = 'png',
  width = 120,
  height = 100,
  units = 'mm'
)

# END
