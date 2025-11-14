################################################################## RESHAPE

# turn categorical ivs into dummies
experiment_data %<>%
  haven::zap_labels(colnames(.)) %>%
  tidyr::pivot_longer(
    cols = all_of(c(
      "bula",
      "intk",
      "sample1",
      "hhgr",
      "female",
      "age_cat",
      "number_waves"
    )),
    names_to = "variable",
    values_to = "value"
  ) %>%
  dplyr::mutate(dummy = 1) %>%
  tidyr::pivot_wider(names_from = c("variable", "value"), values_from = "dummy", values_fill = list(dummy = 0))

############################################################## RESHAPE END




################################################################## BALANCE

options("modelsummary_factory_default" = "markdown")
modelsummary::datasummary_balance(
  participation_d +
    participation_lag_d +
    tmp_lag_d +
    intk_1 + intk_2 + intk_3 +
    hhgr_1 + hhgr_2 + hhgr_3 + hhgr_4 +
    bula_1 + bula_2 + bula_3 + bula_4 + bula_5 + bula_6 +
    bula_7 + bula_8 + bula_9 + bula_10 + bula_11 + bula_12 +
    bula_13 + bula_14 + bula_15 + bula_16 +
    sample1_30 + sample1_31 + sample1_34 + sample1_41 +
    female_1 + female_0 + female_NA +
    age_cat_1 + age_cat_2 + age_cat_3 + age_cat_4 + age_cat_NA +
    number_waves_1 + number_waves_2 + number_waves_3 + number_waves_4
  ~ treatment,
  data = experiment_data,
  output = "markdown",
  stars = c("*" = .1, "**" = .05, "***" = 0.01, "****" = 0.001),
  fmt = fmt_decimal(digits = 3, pdigits = 3)
)

############################################################## BALANCE END




############################################################## REGRESSIONS

# table 2, column (1): all households, without controls
simple_model <- glm(
  formula = participation_d ~ treatment,
  family = binomial(), data = experiment_data
)

summary(simple_model)
summary(margins::margins(simple_model))
nrow(simple_model$model)
pscl::pR2(simple_model)["McFadden"]
logLik(simple_model)

# table 2, column (2): all households, with controls
full_model <- glm(
  formula = participation_d ~ treatment +
    intk_1 +
    intk_3 +
    hhgr_2 +
    hhgr_3 +
    hhgr_4 +
    sample1_30 +
    sample1_31 +
    sample1_34 +
    number_waves_1 +
    number_waves_2 +
    number_waves_4 +
    female_1 +
    age_cat_2 +
    age_cat_3 +
    age_cat_4,
  family = binomial(), data = experiment_data %>% dplyr::filter(female_NA == 0 & age_cat_NA == 0) # drop households with missing info on anchor person's sex and age
)

summary(full_model)
summary(margins::margins(full_model))
nrow(full_model$model)
pscl::pR2(full_model)["McFadden"]
logLik(full_model)

# table 2, column (3): participants, with controls
part_model <- glm(
  formula = participation_d ~ treatment +
    intk_1 +
    intk_3 +
    hhgr_2 +
    hhgr_3 +
    hhgr_4 +
    sample1_30 +
    sample1_31 +
    sample1_34 +
    number_waves_1 +
    number_waves_2 +
    number_waves_4 +
    female_1 +
    age_cat_2 +
    age_cat_3 +
    age_cat_4,
  family = binomial(), data = experiment_data %>% dplyr::filter(female_NA == 0 & age_cat_NA == 0 & participation_lag_d == 1)
)

summary(part_model)
summary(margins::margins(part_model))
nrow(part_model$model)
pscl::pR2(part_model)["McFadden"]
logLik(part_model)


tmp_model <- glm(
  formula = participation_d ~ treatment +
    intk_1 +
    intk_3 +
    hhgr_2 +
    hhgr_3 +
    hhgr_4 +
    sample1_30 +
    sample1_31 +
    sample1_34 +
    number_waves_1 +
    number_waves_2 +
    female_1 +
    age_cat_2 +
    age_cat_3 +
    age_cat_4,
  family = binomial(), data = experiment_data %>% dplyr::filter(female_NA == 0 & age_cat_NA == 0 & tmp_lag_d == 1)
)

summary(tmp_model)
summary(margins::margins(tmp_model))
nrow(tmp_model$model)
pscl::pR2(tmp_model)["McFadden"]
logLik(tmp_model)

########################################################## REGRESSIONS END
