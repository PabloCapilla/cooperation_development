###
###
### title: How do rainfall and help impact growth during the nestling period?
### author: Pablo Capilla-Lasheras
### description: Script for the analysis of weight post-fledging (days 30 to 45) - Results 2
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

data <- read.csv('./data/clean/02b_mass_data30.csv')
data$X <- NULL
head(data)
range(data$ns_age)
summary(data$ns_age)
sd(data$ns_age)

nrow(data)
length(unique(data$Clutch))
length(unique(data$social_mum))
length(unique(data$Group))

#####

##
##
##### Initial visualisation of weight against age #####
##
##

## Initial visualisation of weight against age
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
  labs(x = 'Age (days)', y = 'Weight (g)')

#####

##
##
##### Model 1: mass day 30-45, including the interaction between helper number and rainfall #####
##
##

model_weight1 <- lmer(
  Weight ~
    # interaction between rainfall and help
    scale(pre_rainfall):helperNumber +

    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    ns_age +

    # controlling predictors
    brood_size +
    Sex +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = data
)
summary(model_weight1)

# check model residuals
model_residuals <- DHARMa::simulateResiduals(
  fittedModel = model_weight1,
  n = 500
)
DHARMa::testResiduals(model_residuals) # all tests look fairly okay
performance::check_model(model_weight1)

# Table of results for Model 1
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    `ns_age` = "Age (days)",
    Sex = "Sex",
    brood_size = 'Brood size'
  ),
  model_test = model_weight1,
  test = 'Chisq'
)

#####

##
##
##### Model 2: mass day 30-45, not including the interaction between helper number and rainfall #####
##
##

model_weight2 <- lmer(
  Weight ~
    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    ns_age +

    # controlling predictors
    brood_size +
    Sex +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = data
)
summary(model_weight2)

# Table of results for Model 2
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    `ns_age` = "Age (days)",
    Sex = "Sex",
    brood_size = 'Brood size'
  ),
  model_test = model_weight2,
  test = 'Chisq'
) -> table_5

gtsave(data = table_5, filename = './tables/Table_5.html')

#####

##
##
##### Visualisation of model predictions: effect of rainfall #####
##
##

pred <- predictions(
  model = model_weight2,
  by = c('pre_rainfall'),
  newdata = datagrid(
    pre_rainfall = seq(0, max(data %>% pull(pre_rainfall)), 0.5)
  ),
  type = 'response',
  re.form = NA
)

# plot model predictions
ggplot(data = pred, aes(x = pre_rainfall, y = estimate)) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    legend.position = 'top',
    panel.grid = element_blank()
  ) +
  scale_color_manual(values = c('#d73027', '#4575b4'), name = 'Rainfall (mm)') +
  scale_fill_manual(values = c('#d73027', '#4575b4'), name = 'Rainfall (mm)') +
  labs(
    x = 'Developmental rainfall',
    y = 'Post-fledging weight (days 30-45) \u00B1 SE'
  ) +
  geom_point(
    data = data,
    aes(x = pre_rainfall, y = Weight),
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
  )

#####

##
##
##### Model 3: effects of developmental rainfall and help on post-fledging tarsus length #####
##
##
data_tarsus <- data |>
  filter(!is.na(Tarsus))

model_tarsus <- lmer(
  Tarsus ~
    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    ns_age +

    # controlling predictors
    brood_size +
    Sex +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = data_tarsus
)
summary(model_tarsus)

drop1(
  update(model_tarsus, . ~ . + scale(pre_rainfall):helperNumber),
  test = 'Chisq'
)

# Table of results for Model 3
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    ns_age = "Age (days)",
    Sex = "Sex",
    brood_size = 'Brood size'
  ),
  model_test = model_tarsus,
  test = 'Chisq'
) -> table_s2

gtsave(data = table_s2, filename = './tables/Table_S2.html')

#####

##
##
##### Model 4: effects of developmental rainfall and help on post-fledging wing length #####
##
##
data_wing <- data |>
  filter(!is.na(Wing))

model_wing <- lmer(
  Wing ~
    # main predictors of interest
    scale(pre_rainfall) +
    helperNumber +
    ns_age +

    # controlling predictors
    brood_size +
    Sex +

    (1 | clutch_id) +
    (1 | group_id) +
    (1 | season) +
    (1 | mother_id),
  data = data_wing
)

summary(model_wing)
drop1(
  update(model_wing, . ~ . + scale(pre_rainfall):helperNumber),
  test = 'Chisq'
)


# Table of results for Model 4
table_results(
  label_list = list(
    `scale(pre_rainfall)` = 'Developmental rainfall (mm)',
    helperNumber = 'Helper number',
    `ns_age` = "Age (days)",
    Sex = "Sex",
    brood_size = 'Brood size'
  ),
  model_test = model_wing,
  test = 'Chisq'
) -> table_s3

gtsave(data = table_s3, filename = './tables/Table_S3.html')
