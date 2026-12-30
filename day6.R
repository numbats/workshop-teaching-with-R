## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: todays-data
library(broom)
library(rsample)
library(parsnip)
library(workflows)
library(yardstick)
recorders <- read_csv(here::here("data", "samoa-inat.csv")) |>
  filter(recordedBy %in% c("John Barkla", "Marisa Agarwal")) |>
  transmute(recorder = factor(recordedBy,
              levels = c("John Barkla", "Marisa Agarwal")),
            lon = decimalLongitude, lat = decimalLatitude,
            east = 10 * lon, north = 10 * lat, kingdom, month)
tb <- read_csv(here::here("data", "who-tb-pacific.csv"))


## -----------------------------------------------------------------------------
#| label: logistic-regression
#| fig-width: 6
#| fig-height: 4
samoa_map <- rnaturalearth::ne_countries(scale = 50,
  country = "Samoa", returnclass = "sf")
ggplot() +
  geom_sf(data = samoa_map, fill = "grey90") +
  geom_point(data = recorders,
             aes(x = lon, y = lat, colour = recorder),
             alpha = 0.6) +
  labs(x = NULL, y = NULL, colour = NULL) +
  theme(legend.position = "bottom")


## -----------------------------------------------------------------------------
#| label: logistic-regression-2
#| code-fold: false
recorders_glm <- glm(recorder ~ east + north,
                     family = binomial,
                     data = recorders)
recorders_glm


## -----------------------------------------------------------------------------
#| label: tidy-coefficients
tidy(recorders_glm, conf.int = TRUE) |>
  select(term, estimate, std.error, conf.low, conf.high)


## -----------------------------------------------------------------------------
#| label: tidy-coefficients-2
tidy(recorders_glm, exponentiate = TRUE, conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  select(term, estimate, conf.low, conf.high)


## -----------------------------------------------------------------------------
#| label: glance-fit
glance(recorders_glm)


## -----------------------------------------------------------------------------
#| label: classes-separate-perfectly
#| warning: true
count(recorders, recorder, kingdom)
recorders_glm2 <- glm(recorder ~ east + north + kingdom,
                      family = binomial,
                      data = recorders)


## -----------------------------------------------------------------------------
#| label: classes-separate-perfectly-2
bind_rows(location = glance(recorders_glm),
          plus_kingdom = glance(recorders_glm2),
          .id = "model") |>
  select(model, deviance, AIC)


## -----------------------------------------------------------------------------
#| label: poisson-regression-counts
tb_samoa <- tb |>
  filter(country == "Samoa", year >= 1990) |>
  mutate(year0 = year - 2000)
tb_pois <- glm(c_newinc ~ year0, family = poisson,
               data = tb_samoa)
tidy(tb_pois, exponentiate = TRUE, conf.int = TRUE) |>
  select(term, estimate, std.error, conf.low, conf.high)


## -----------------------------------------------------------------------------
#| label: poisson-regression-counts-2
#| fig-width: 6
#| fig-height: 4
augment(tb_pois, type.predict = "response") |>
  ggplot(aes(x = year0 + 2000)) +
  geom_point(aes(y = c_newinc)) +
  geom_line(aes(y = .fitted), colour = "#027EB6") +
  labs(x = NULL, y = "TB cases")


## -----------------------------------------------------------------------------
#| label: augment-diagnostics
#| fig-width: 6
#| fig-height: 4
augment(tb_pois, type.residuals = "pearson") |>
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point() +
  labs(x = "Fitted (log scale)",
       y = "Pearson residual")


## -----------------------------------------------------------------------------
#| label: augment-diagnostics-2
glance(tb_pois) |>
  mutate(dispersion = deviance / df.residual) |>
  select(deviance, df.residual, dispersion)


## -----------------------------------------------------------------------------
#| label: one-model-each
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
tb_trends <- tb |>
  filter(year >= 2000, c_newinc > 0) |>
  nest(data = -country) |>
  filter(map_int(data, nrow) >= 15) |>
  mutate(fit = map(data, \(d) glm(c_newinc ~ year,
                     family = quasipoisson, data = d)),
         coefs = map(fit, \(f) tidy(f, exponentiate = TRUE,
                                    conf.int = TRUE))) |>
  unnest(coefs) |>
  filter(term == "year")
ggplot(tb_trends, aes(x = estimate,
    y = fct_reorder(country, estimate))) +
  geom_vline(xintercept = 1, colour = "grey60") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
  labs(x = "Change in TB cases per year (ratio)", y = NULL)


## -----------------------------------------------------------------------------
#| label: question-machine-learning
#| fig-width: 14
#| fig-height: 5
#| out-width: 90%
exports <- read_csv(here::here("data", "SBS-exports.csv")) |>
  filter(FREQ == "M", TRANSFORMATION == "N") |>
  transmute(commodity = COMMODITY, month = yearmonth(TIME_PERIOD),
            value = OBS_VALUE)
hs_names <- read_csv(here::here("data", "hs-chapters.csv"))
events <- tribble(
  ~event,                      ~start,
  "Global financial crisis",   "2008-09-01",
  "Yazaki factory closes",     "2017-09-01",
  "COVID border closure",      "2020-03-01",
  "Borders reopen",            "2022-08-01") |>
  mutate(start = as.Date(start))
exports |>
  filter(commodity %in% c("HS_85", "HS_27", "HS_03", "HS_22")) |>
  left_join(hs_names, by = "commodity") |>
  ggplot(aes(x = as.Date(month), y = value)) +
  geom_vline(data = events, aes(xintercept = start),
             colour = "#D93F00", linetype = 2) +
  geom_line(linewidth = 0.3) +
  facet_wrap(~chapter, ncol = 2, scales = "free_y") +
  labs(x = NULL, y = "Exports (WST '000)")


## -----------------------------------------------------------------------------
#| label: turning-question-classification
#| code-fold: false
period_names <- c("before GFC", "GFC",
  "after GFC", "after Yazaki closure",
  "COVID border closure", "after reopening")
label_period <- function(month) {
  cut(as.Date(month),
      breaks = as.Date(c("2000-01-01", "2008-09-01",
        "2009-10-01", "2017-09-01", "2020-03-01",
        "2022-08-01", "2030-01-01")),
      labels = period_names, right = FALSE)
}


## -----------------------------------------------------------------------------
#| label: long-wide
#| code-fold: false
exports |> head(3)
exports_wide <- exports |>
  filter(grepl("^HS_", commodity)) |>
  pivot_wider(names_from = commodity,
              values_from = value)
dim(exports_wide)


## -----------------------------------------------------------------------------
#| label: long-wide-2
#| code-fold: false
exports_wide |> select(month, HS_01:HS_04) |> head(4)


## -----------------------------------------------------------------------------
#| label: missing-values-zeros
#| code-fold: false
miss_var_summary(exports_wide) |> head(4)
exports_wide |>
  mutate(n_miss = rowSums(is.na(pick(starts_with("HS_"))))) |>
  filter(n_miss > 2) |>
  select(month, n_miss)


## -----------------------------------------------------------------------------
#| label: preparing-data-modelling
#| code-fold: false
exports_model <- exports_wide |>
  select(-HS_79) |>
  filter(month != yearmonth("2023 Sep")) |>
  mutate(across(starts_with("HS_"), \(x) replace_na(x, 0)),
         period = label_period(month)) |>
  select(month, period, where(\(x) !is.numeric(x) || mean(x == 0) < 0.9))
dim(exports_model)
count(exports_model, period)


## -----------------------------------------------------------------------------
#| label: splitting-classification-stratify
d_unb <- tibble(y = c(rep("A", 2), rep("B", 10)),
                x = runif(12))
set.seed(132)
d_unb_split <- initial_split(d_unb, prop = 0.70)
training(d_unb_split)$y
testing(d_unb_split)$y


## -----------------------------------------------------------------------------
#| label: splitting-classification-stratify-2
d_unb_strata <- initial_split(d_unb, prop = 0.70,
                              strata = y)
training(d_unb_strata)$y
testing(d_unb_strata)$y


## -----------------------------------------------------------------------------
#| label: step-split-data
#| code-fold: false
set.seed(1213)
exports_split <- initial_split(exports_model, prop = 0.75,
                               strata = period)
exports_train <- training(exports_split) |> select(-month)
exports_test <- testing(exports_split)
exports_split


## -----------------------------------------------------------------------------
#| label: step-specify-fit
#| code-fold: false
tree_spec <- decision_tree() |>
  set_engine("rpart") |>
  set_mode("classification")
tree_spec


## -----------------------------------------------------------------------------
#| label: step-specify-fit-2
#| code-fold: false
tree_fit <- tree_spec |>
  fit(period ~ ., data = exports_train)


## -----------------------------------------------------------------------------
#| label: step-predict-measure
#| code-fold: false
tree_pred <- exports_test |>
  bind_cols(predict(tree_fit, exports_test))
tree_pred |> accuracy(period, .pred_class)


## -----------------------------------------------------------------------------
#| label: step-predict-measure-2
#| code-fold: false
tree_pred |> conf_mat(period, .pred_class)


## -----------------------------------------------------------------------------
#| label: what-tree-learn
#| fig-width: 14
#| fig-height: 5.5
#| out-width: 95%
tree_fit |>
  extract_fit_engine() |>
  rpart.plot::rpart.plot(type = 2, extra = 0,
                         roundint = FALSE, tweak = 1.1,
                         box.palette = "Blues")


## -----------------------------------------------------------------------------
#| label: random-forests
#| code-fold: false
forest_spec <- rand_forest(trees = 1000) |>
  set_engine("randomForest",
             importance = TRUE) |>
  set_mode("classification")
set.seed(1214)
forest_fit <- forest_spec |>
  fit(period ~ ., data = exports_train)


## -----------------------------------------------------------------------------
#| label: random-forests-2
#| code-fold: false
forest_pred <- exports_test |>
  bind_cols(predict(forest_fit, exports_test))
forest_pred |> accuracy(period, .pred_class)
forest_pred |> conf_mat(period, .pred_class)


## -----------------------------------------------------------------------------
#| label: commodities-matter
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
forest_imp_all <- forest_fit |>
  extract_fit_engine() |>
  randomForest::importance(scale = FALSE) |>
  as_tibble(rownames = "commodity")
forest_importance <- forest_imp_all |>
  select(commodity, importance = MeanDecreaseAccuracy) |>
  left_join(hs_names, by = "commodity") |>
  slice_max(importance, n = 10)
ggplot(forest_importance,
       aes(x = importance,
           y = fct_reorder(paste(commodity, chapter), importance))) +
  geom_col(fill = "#027EB6") +
  labs(x = "Permutation importance", y = NULL)


## -----------------------------------------------------------------------------
#| label: commodities-mark-period
#| fig-width: 12
#| fig-height: 5
#| out-width: 85%
forest_imp_all |>
  filter(commodity %in% forest_importance$commodity) |>
  select(commodity, all_of(period_names)) |>
  pivot_longer(-commodity, names_to = "period",
               values_to = "importance") |>
  left_join(hs_names, by = "commodity") |>
  mutate(period = factor(period, levels = period_names),
         label = fct_reorder(paste(commodity, chapter),
                             importance, max)) |>
  ggplot(aes(x = period, y = label, fill = importance)) +
  geom_tile(colour = "white") +
  scale_fill_continuous_sequential(palette = "Blues 3") +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))


## -----------------------------------------------------------------------------
#| label: commodities-changed-when
#| fig-width: 14
#| fig-height: 5
#| out-width: 90%
exports_model |>
  select(month, period,
         all_of(forest_importance$commodity[1:4])) |>
  pivot_longer(starts_with("HS_"), names_to = "commodity",
               values_to = "value") |>
  left_join(hs_names, by = "commodity") |>
  ggplot(aes(x = as.Date(month), y = value, colour = period)) +
  geom_point(size = 0.8) +
  facet_wrap(~chapter, ncol = 2, scales = "free_y") +
  scale_colour_discrete_qualitative(palette = "Dark 3") +
  labs(x = NULL, y = "Exports (WST '000)", colour = NULL)


## -----------------------------------------------------------------------------
#| label: comparing-models
null_fit <- null_model() |>
  set_engine("parsnip") |>
  set_mode("classification") |>
  fit(period ~ ., data = exports_train)
model_fits <- list(null = null_fit, tree = tree_fit,
                   forest = forest_fit)
map(model_fits, \(m) exports_test |>
      bind_cols(predict(m, exports_test)) |>
      accuracy(period, .pred_class)) |>
  list_rbind(names_to = "model") |>
  select(model, accuracy = .estimate)


## -----------------------------------------------------------------------------
#| label: generalised-additive-models
#| code-fold: false
exports_total <- exports |>
  filter(commodity == "_T") |>
  mutate(date = as.Date(month),
         time = year(date) + (month(date) - 1) / 12,
         mon = month(date))
gam_fit <- gen_additive_mod() |>
  set_engine("mgcv") |>
  set_mode("regression") |>
  fit(log10(value) ~ s(time, k = 30) +
        s(mon, bs = "cc", k = 6),
      data = exports_total)


## -----------------------------------------------------------------------------
#| label: generalised-additive-models-2
#| fig-width: 6
#| fig-height: 4.5
exports_total |>
  bind_cols(predict(gam_fit, exports_total)) |>
  ggplot(aes(x = as.Date(month))) +
  geom_vline(data = events, aes(xintercept = start),
             colour = "#D93F00", linetype = 2) +
  geom_line(aes(y = log10(value)), colour = "grey60") +
  geom_line(aes(y = .pred), colour = "#027EB6") +
  labs(x = NULL, y = "log10 total exports")


## -----------------------------------------------------------------------------
#| label: workflows
#| code-fold: false
forest_wf <- workflow() |>
  add_formula(period ~ .) |>
  add_model(forest_spec)
set.seed(1214)
forest_wf_fit <- fit(forest_wf, data = exports_train)
predict(forest_wf_fit, exports_test) |> head(3)


## -----------------------------------------------------------------------------
#| label: solutions-exercises-1
#| eval: false
# tb_fiji <- tb |> filter(country == "Fiji", year >= 1990)
# fiji_pois <- glm(c_newinc ~ year, family = poisson,
#                  data = tb_fiji)
# tidy(fiji_pois, exponentiate = TRUE, conf.int = TRUE)
# glance(fiji_pois) |> mutate(dispersion = deviance / df.residual)
# fiji_quasi <- glm(c_newinc ~ year, family = quasipoisson,
#                   data = tb_fiji)
# tidy(fiji_quasi, exponentiate = TRUE, conf.int = TRUE)


## -----------------------------------------------------------------------------
#| label: solutions-exercises-6
#| eval: false
# set.seed(1214)
# forest_small <- forest_spec |>
#   fit(period ~ ., data = select(exports_train, -HS_85, -HS_27))
# exports_test |>
#   bind_cols(predict(forest_small, exports_test)) |>
#   accuracy(period, .pred_class)
# forest_small |>
#   extract_fit_engine() |>
#   randomForest::importance(scale = FALSE) |>
#   as_tibble(rownames = "commodity") |>
#   slice_max(MeanDecreaseAccuracy, n = 10)

