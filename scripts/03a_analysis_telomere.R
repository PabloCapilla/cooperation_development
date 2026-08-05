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
# install.packages("remotes")

library(partR2)
library(dplyr)
library(lubridate)
library(ggplot2)
library(lme4)
library(marginaleffects)
library(usefulR)
library(gt)

#####

##
##
##### data and data summaries #####
##
##
data <- read.csv(file = './data/03a_telomere_data_repeated.csv')

# data summaries
head(data)
range(data$age)

# how many individuals with 3 or 2 obsevations?
obs3 <- data |>
  group_by(ind_id) |>
  count() |>
  arrange(desc(n)) |>
  slice(which(n == 3)) |>
  nrow()

obs2 <- data |>
  group_by(ind_id) |>
  count() |>
  arrange(desc(n)) |>
  slice(which(n == 2)) |>
  nrow()

total_ind <- obs3 + obs2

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
##### Model 1: within individual change in telomere length, no interactions #####
##
##
model_RTL_2 <- update(
  model_RTL_1,
  . ~ . -
    cent_age:scale(pre_rainfall) -
    mean_age:helperNumber
)
summary(model_RTL_2)
drop1(model_RTL_2, test = 'Chisq')

# calculating var explained by random effects
vc <- as.data.frame(VarCorr(model_RTL_2))

var_total <- sum(vc$vcov)
var_bird_id <- vc$vcov[1]
var_clutch_id <- vc$vcov[2]
var_mother_id <- vc$vcov[3]
var_group_id <- vc$vcov[4]
var_plate_id <- vc$vcov[5]
var_season <- vc$vcov[6]

var_random <- sum(vc$vcov[1:6])

var_bird_id / var_total
var_clutch_id / var_total
var_mother_id / var_total
var_group_id / var_total
var_plate_id / var_total
var_season / var_total
var_random / var_total

# how much variation is explained by helpers and rainfall?
R2_helpers_rainfall_marginal <- partR2(
  model_RTL_2,
  partvars = c("helperNumber", "cent_age"),
  R2_type = "marginal",
  nboot = 100,
  data = data
)

summary(R2_helpers_rainfall_marginal)

R2_helpers_rainfall_conditional <- partR2(
  model_RTL_2,
  partvars = c("helperNumber", "cent_age"),
  R2_type = "conditional",
  nboot = 100,
  data = data
)

summary(R2_helpers_rainfall_conditional)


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
  test = 'Chisq',
  digits_est = 2
) -> table_6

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
  test = 'Chisq',
  digits_est = 4
) -> table_6_4d

gtsave(data = table_6, filename = './tables/Table_6.html')
gtsave(data = table_6_4d, filename = './tables/Table_6_4d.html')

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

######

##
##
##### Complementary models to further inspect help effect on TL: data when helper number = 0 #####
##
##
data_below <- data |>
  filter(helperNumber == 0)
nrow(data_below)

summary(data$helperNumber)
summary(data_below$helperNumber)

model_RTL_below <- lmer(
  RTL ~
    # interactions of interest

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
  data = data_below
)
summary(model_RTL_below)
drop1(model_RTL_below, test = 'Chisq')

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
  model_test = model_RTL_below,
  test = 'Chisq'
)

#####

##
##
##### Complementary models to further inspect help effect on TL: data when helper number > 0 #####
##
##
data_above <- data |>
  filter(helperNumber > 0)
nrow(data_above)

summary(data$helperNumber)
summary(data_above$helperNumber)

model_RTL_above <- lmer(
  RTL ~
    # interactions of interest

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
  data = data_above
)
summary(model_RTL_above)
drop1(model_RTL_above, test = 'Chisq')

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
  model_test = model_RTL_above,
  test = 'Chisq'
)

##
##
##### Complementary models to further inspect help effect on TL: data below 0 delta age #####
##
##
data_neg_delta <- data |>
  filter(cent_age < -2.5)
nrow(data_neg_delta)


model_RTL_neg_delta <- lmer(
  RTL ~
    # interactions of interest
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
  data = data_neg_delta
)
summary(model_RTL_neg_delta)
drop1(model_RTL_neg_delta, test = 'Chisq')

#####

##
##
##### Complementary models to further inspect help effect on TL: data at first sampling #####
##
##
data_initial_TL <- data |>
  group_by(ind_id) |>
  arrange(age) |>
  filter(row_number() == 1)


model_RTL_initial_TL <- lmer(
  RTL ~
    #main predictors of interest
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
    (1 | mother_id),
  data = data_initial_TL
)
summary(model_RTL_initial_TL)
drop1(model_RTL_initial_TL, test = 'Chisq')

##
##
##### Complementary models to further inspect help effect on TL: delta - mean interaction #####
##
##
model_RTL_delta_mean <- lmer(
  RTL ~
    # interactions of interest
    cent_age:mean_age +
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
  data = data
)

summary(model_RTL_delta_mean)
drop1(model_RTL_delta_mean, test = 'Chisq')

# Table of results for RTL Model 1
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
  model_test = model_RTL_delta_mean,
  test = 'Chisq'
)

## helper function to expand digits in table of results
table_results_4d <- function(label_list, model_test, test) {
  table_00 <- gtsummary::tbl_regression(
    x = model_test,
    intercept = TRUE,
    label = label_list,
    estimate_fun = ~ gtsummary::style_number(.x, digits = 4)
  )
  table_01 <- gtsummary::add_global_p(
    x = table_00,
    anova_fun = drop1_output,
    test = test
  )
  table_01 <- gtsummary::bold_p(table_01, t = 0.05)
  table_01 <- gtsummary::bold_labels(table_01)
  table_01 <- gtsummary::italicize_levels(table_01)
  table_01 <- gtsummary::modify_table_body(x = table_01, fun = function(x) {
    output <- dplyr::left_join(
      x = x,
      y = dplyr::select(
        drop1_output(model_test = model_test, test = test),
        variable = term,
        Chisq = statistic,
        df
      ),
      by = "variable"
    )
    output$df <- base::ifelse(output$row_type == "label", output$df, NA)
    output$Chisq <- base::ifelse(output$row_type == "label", output$Chisq, NA)
    output
  })
  table_02 <- gtsummary::modify_fmt_fun(
    x = table_01,
    c(Chisq) ~
      function(x) gtsummary::style_number(x, digits = 4)
  )
  table_02 <- gtsummary::modify_fmt_fun(
    x = table_02,
    c(std.error) ~
      function(x) gtsummary::style_number(x, digits = 4)
  )
  table_02 <- gtsummary::modify_fmt_fun(
    x = table_02,
    c(p.value) ~
      function(x) gtsummary::style_number(x, digits = 3)
  )
  table_02 <- gtsummary::modify_table_body(x = table_02, fun = function(x) {
    dplyr::relocate(x, p.value, .after = df)
  })
  table_02 <- gtsummary::modify_header(table_02, label ~ "**Fixed effect**")
  table_02 <- gtsummary::modify_header(
    table_02,
    std.error ~
      "**SE**"
  )
  table_02 <- gtsummary::modify_header(
    table_02,
    estimate ~
      "**Estimate**"
  )
  if (test == "Chisq") {
    table_02 <- gtsummary::modify_header(table_02, df ~ "**df**")
    table_02 <- gtsummary::modify_header(
      table_02,
      Chisq ~
        gt::html("<b>&chi;<sup>2</sup></b>")
    )
  } else {
    table_02 <- gtsummary::modify_header(
      table_02,
      Chisq ~
        "**F**"
    )
  }
  table_02 <- gtsummary::as_gt(table_02)
  table_02 <- gt::opt_footnote_marks(data = table_02, marks = "LETTERS")
  table_02
}
