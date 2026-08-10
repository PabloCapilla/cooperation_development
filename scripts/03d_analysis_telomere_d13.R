###
###
### title: How do rainfall and help impact telomere dynamics during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of RTL at day 13 of age - Results 3
###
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
data <- read.csv(file = './data/03a_telomere_data_repeated.csv')
head(data)
range(data$age)
mean(data$age)
nrow(data)
length(unique(data$ind_id))
summary(data$age)

#####

##
##
##### Model 1: telomere length at day 13of age #####
##
##

data_d13 <- data |>
  filter(age >= 12 & age <= 14)
summary(data_d13)

model_RTL_13 <- lmer(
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
  data = data_d13
)
summary(model_RTL_13)
drop1(model_RTL_13, test = 'Chisq')


## table of results
table_results_4d(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    age = "age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Sex'
  ),
  model_test = model_RTL_13,
  test = 'Chisq'
)


#####

##
##
##### Model 2: telomere model restricted to age 5 and age 13 #####
##
##
data_d5_d13 <- data |>
  filter(age >= 5 & age <= 14)
summary(data_d5_d13$age)


model_RTL_5_13 <- lmer(
  RTL ~
    # interactions of interest
    cent_age:scale(pre_rainfall) +
    cent_age:helperNumber +
    mean_age:helperNumber +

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
  data = data_d5_d13
)

summary(model_RTL_5_13)
drop1(model_RTL_5_13, test = 'Chisq')

summary(update(
  model_RTL_5_13,
  . ~ . -
    cent_age:helperNumber -
    mean_age:helperNumber -
    cent_age:scale(pre_rainfall)
))

drop1(
  update(
    model_RTL_5_13,
    . ~ . -
      cent_age:helperNumber -
      mean_age:helperNumber -
      cent_age:scale(pre_rainfall)
  ),
  test = 'Chisq'
)

# Table of results
table_results_4d(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    cent_age = "\u0394 age (days)",
    mean_age = "\u03bc age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Offspring Sex'
  ),
  model_test = model_RTL_5_13,
  test = 'Chisq'
)
######

##
##
##### Visualisation of model predictions: effect of delta age and helper number #####
##
##
length(data_d5_d13$helperNumber[data$helperNumber != 0]) # with helpers
length(data_d5_d13$helperNumber[data$helperNumber == 0]) # no helpers
# model predictions
pred <- predictions(
  model = model_RTL_5_13,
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
data_d5_d13$below_above_gs <- ifelse(
  data_d5_d13$helperNumber == 0,
  0,
  as.numeric(quantile(
    data_d5_d13$helperNumber[data_d5_d13$helperNumber != 0],
    0.50
  ))
)

# plot model predictions
delta_age_axis <- expression(
  paste("Offspring ", Delta, " age (days)", sep = "")
)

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
  labs(
    x = delta_age_axis,
    y = 'RTL \u00B1 SE',
    title = 'day 5 to day 13 data'
  ) +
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
  ) -> fig_d5_d13


ggsave(
  filename = './plots/plot_d5_d13.png',
  plot = fig_d5_d13,
  device = 'png',
  width = 120,
  height = 100,
  units = 'mm'
)

#####

##
##
##### Model 3: telomere model restricted to above age 13 #####
##
##
data_more_d13 <- data |>
  filter(age >= 12)
summary(data_more_d13$age)


model_RTL_more_13 <- lmer(
  RTL ~
    # interactions of interest
    cent_age:scale(pre_rainfall) +
    cent_age:helperNumber +
    mean_age:helperNumber +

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
  data = data_more_d13
)

summary(model_RTL_more_13)
drop1(model_RTL_more_13, test = 'Chisq')


# Table of results
table_results_4d(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    cent_age = "\u0394 age (days)",
    mean_age = "\u03bc age (days)",
    `scale(SAMPLE.STORAGE.DURATION.DAYS)` = 'Storage (days)',
    Hatched = 'Brood size',
    SEX = 'Offspring Sex'
  ),
  model_test = model_RTL_more_13,
  test = 'Chisq'
)
######

##
##
##### Visualisation of model predictions: effect of delta age and helper number #####
##
##
summary(data_more_d13$mean_age)
length(data_more_d13$helperNumber[data$helperNumber != 0]) # with helpers
length(data_more_d13$helperNumber[data$helperNumber == 0]) # no helpers
# model predictions
pred <- predictions(
  model = model_RTL_more_13,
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
data_more_d13$below_above_gs <- ifelse(
  data_more_d13$helperNumber == 0,
  0,
  as.numeric(quantile(
    data_more_d13$helperNumber[data_more_d13$helperNumber != 0],
    0.50
  ))
)

# plot model predictions
delta_age_axis <- expression(
  paste("Offspring ", Delta, " age (days)", sep = "")
)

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
  labs(
    x = delta_age_axis,
    y = 'RTL \u00B1 SE',
    title = 'day 13 to day 30 data'
  ) +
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
  ) -> fig_more_d13


ggsave(
  filename = './plots/plot_d13_d30.png',
  plot = fig_more_d13,
  device = 'png',
  width = 120,
  height = 100,
  units = 'mm'
)
