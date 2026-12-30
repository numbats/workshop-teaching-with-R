## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: mean-median
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
rugby |>
  summarise(mean = mean(diff), median = median(diff))
rugby |>
  arrange(diff) |>
  select(opponent, played, won, diff) |>
  head(3)


## -----------------------------------------------------------------------------
#| label: mean-median-2
#| fig-width: 6
#| fig-height: 3.5
ggplot(rugby, aes(x = diff)) +
  geom_dotplot(binwidth = 15, fill = "#027EB6") +
  geom_vline(xintercept = c(mean(rugby$diff),
                            median(rugby$diff)),
             linetype = c(2, 1)) +
  labs(x = "Points difference (for - against)", y = NULL) +
  theme(axis.text.y = element_blank())


## -----------------------------------------------------------------------------
#| label: summaries-groups
crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE)
crop_yield |>
  summarise(n = n(), mean = mean(yield), median = median(yield),
            sd = sd(yield), iqr = IQR(yield), .by = country) |>
  arrange(desc(median)) |>
  head(5)


## -----------------------------------------------------------------------------
#| label: averages-averages
rugby |>
  summarise(
    mean_of_pct = mean(win_pct),
    overall_pct = 100 * sum(won) / sum(played),
    weighted = weighted.mean(win_pct, played))


## -----------------------------------------------------------------------------
#| label: simulation-why
#| code-fold: false
set.seed(2027)
rnorm(5, mean = 0, sd = 1)
rbinom(5, size = 10, prob = 0.45)
sample(c("win", "lose"), size = 5, replace = TRUE)


## -----------------------------------------------------------------------------
#| label: simulating-season
#| fig-width: 6
#| fig-height: 3.5
set.seed(2)
seasons <- tibble(
  wins = rbinom(10000, size = 10, prob = 0.45))
ggplot(seasons, aes(x = wins)) +
  geom_bar(fill = "#027EB6") +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Wins in a 10-match season",
       y = "Number of seasons")


## -----------------------------------------------------------------------------
#| label: simulating-season-2
#| code-fold: false
mean(seasons$wins >= 7)
1 - pbinom(6, size = 10, prob = 0.45)


## -----------------------------------------------------------------------------
#| label: simulating-sampling-distribution
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
set.seed(15)
sample_means <- expand_grid(n = c(2, 5, 30), rep = 1:2000) |>
  mutate(mean = map_dbl(n, \(k) mean(sample(crop_yield$yield, k))))
ggplot(sample_means, aes(x = mean)) +
  geom_histogram(bins = 50, fill = "#027EB6") +
  facet_wrap(~n, scales = "free_y",
             labeller = label_both) +
  labs(x = "Sample mean yield", y = NULL)


## -----------------------------------------------------------------------------
#| label: bootstrap-idea
#| code-fold: false
library(rsample)
set.seed(115)
tiny <- tibble(id = 1:10)
tiny_boot <- bootstraps(tiny, times = 3)
analysis(tiny_boot$splits[[1]])$id |> sort()
assessment(tiny_boot$splits[[1]])$id


## -----------------------------------------------------------------------------
#| label: bootstrap-confidence-interval
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
median(rugby$diff)
set.seed(2027)
rugby_boot <- bootstraps(rugby, times = 1000)
boot_medians <- map_dbl(rugby_boot$splits,
  \(s) median(analysis(s)$diff))
quantile(boot_medians, c(0.025, 0.975))


## -----------------------------------------------------------------------------
#| label: bootstrap-confidence-interval-2
#| fig-width: 6
#| fig-height: 4
tibble(median = boot_medians) |>
  ggplot(aes(x = median)) +
  geom_histogram(binwidth = 2, fill = "#027EB6") +
  geom_vline(xintercept = quantile(boot_medians,
               c(0.025, 0.975)), linetype = 2) +
  labs(x = "Bootstrap median points difference")


## -----------------------------------------------------------------------------
#| label: permutation-test
#| code-fold: false
observed <- cor(log(rugby$played), rugby$win_pct)
observed
set.seed(1)
shuffled <- map_dbl(1:1000, \(i)
  cor(log(rugby$played), sample(rugby$win_pct)))
mean(abs(shuffled) >= abs(observed))


## -----------------------------------------------------------------------------
#| label: permutation-test-2
#| fig-width: 6
#| fig-height: 4
tibble(correlation = shuffled) |>
  ggplot(aes(x = correlation)) +
  geom_histogram(binwidth = 0.05, fill = "grey70") +
  geom_vline(xintercept = observed,
             colour = "#D93F00", linewidth = 1) +
  labs(x = "Correlation, after shuffling win %")


## -----------------------------------------------------------------------------
#| label: fitting-linear-model
#| code-fold: false
crop_yield <- read_csv(
  here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE)
samoa <- crop_yield |> filter(country == "Samoa")
samoa_lm <- lm(yield ~ year, data = samoa)
samoa_lm


## -----------------------------------------------------------------------------
#| label: fitting-linear-model-2
#| fig-width: 6
#| fig-height: 4
ggplot(samoa, aes(x = year, y = yield)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE,
              colour = "#027EB6") +
  labs(x = NULL, y = "Yield (kg per hectare)")


## -----------------------------------------------------------------------------
#| label: broom-tidy-model
#| code-fold: false
library(broom)


## -----------------------------------------------------------------------------
#| label: tidy-coefficients
#| code-fold: false
tidy(samoa_lm, conf.int = TRUE) |>
  select(term, estimate, std.error, conf.low, conf.high)


## -----------------------------------------------------------------------------
#| label: glance-fit
#| code-fold: false
glance(samoa_lm) |>
  select(r.squared, sigma, AIC, nobs)


## -----------------------------------------------------------------------------
#| label: glance-fit-2
#| code-fold: false
samoa_cubic <- lm(yield ~ poly(year, 3),
                  data = samoa)
bind_rows(linear = glance(samoa_lm),
          cubic = glance(samoa_cubic),
          .id = "model") |>
  select(model, r.squared, adj.r.squared,
         sigma, AIC)


## -----------------------------------------------------------------------------
#| label: several-predictors-categories
#| code-fold: false
all_lm <- lm(log10(yield) ~ year + country, data = crop_yield)
tidy(all_lm) |> head(4)
glance(all_lm) |> select(r.squared, sigma)


## -----------------------------------------------------------------------------
#| label: augment-fitted-values
#| code-fold: false
samoa_aug <- augment(samoa_lm)
samoa_aug |> select(year, yield, .fitted, .resid, .hat, .cooksd) |> head(4)


## -----------------------------------------------------------------------------
#| label: model-diagnostics-residuals
#| fig-width: 6
#| fig-height: 4
ggplot(samoa_aug, aes(x = .fitted, y = .resid)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point() +
  geom_smooth(se = FALSE, colour = "#D93F00",
              method = "loess") +
  labs(x = "Fitted yield", y = "Residual")


## -----------------------------------------------------------------------------
#| label: residuals-normal-independent
#| fig-width: 5
#| fig-height: 4
#| out-width: 85%
ggplot(samoa_aug, aes(sample = .resid)) +
  stat_qq() + stat_qq_line(colour = "#027EB6")


## -----------------------------------------------------------------------------
#| label: residuals-normal-independent-2
#| fig-width: 5
#| fig-height: 4
#| out-width: 85%
ggplot(samoa_aug, aes(x = year, y = .resid)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line() + geom_point()


## -----------------------------------------------------------------------------
#| label: unusual-influential-points
#| fig-width: 6
#| fig-height: 4
ggplot(samoa_aug, aes(x = .hat, y = .resid,
                      size = .cooksd)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(alpha = 0.6) +
  ggrepel::geom_text_repel(
    data = slice_max(samoa_aug, .cooksd, n = 4),
    aes(label = year), size = 3.5, show.legend = FALSE) +
  labs(x = "Leverage", y = "Residual",
       size = "Cook's distance")


## -----------------------------------------------------------------------------
#| label: training-test-split
#| code-fold: false
set.seed(1215)
samoa_split <- initial_split(samoa, prop = 0.75)
samoa_train <- training(samoa_split)
samoa_test <- testing(samoa_split)
samoa_split
samoa_loess <- loess(yield ~ year, data = samoa_train,
  span = 0.3,
  control = loess.control(surface = "direct"))


## -----------------------------------------------------------------------------
#| label: training-test-split-2
#| fig-width: 6
#| fig-height: 4.5
loess_curve <- tibble(year = 1961:2024) |>
  mutate(.fitted = predict(samoa_loess, pick(year)))
bind_rows(training = samoa_train, test = samoa_test,
          .id = "set") |>
  ggplot(aes(x = year, y = yield)) +
  geom_point(aes(colour = set), size = 2) +
  geom_line(data = loess_curve, aes(y = .fitted)) +
  labs(x = NULL, y = "Yield (kg per hectare)", colour = NULL)


## -----------------------------------------------------------------------------
#| label: training-error-test
rmse <- function(obs, pred) sqrt(mean((obs - pred)^2))
tibble(span = c(0.1, 0.2, 0.5, 1)) |>
  mutate(
    fit = map(span, \(s) loess(yield ~ year,
      data = samoa_train, span = s,
      control = loess.control(surface = "direct"))),
    training = map_dbl(fit, \(f)
      rmse(samoa_train$yield, predict(f, samoa_train))),
    test = map_dbl(fit, \(f)
      rmse(samoa_test$yield, predict(f, samoa_test)))) |>
  select(-fit) |>
  mutate(across(c(training, test), round))


## -----------------------------------------------------------------------------
#| label: k-fold-cross-validation
samoa <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE) |>
  filter(country == "Samoa")
set.seed(1028)
samoa_folds <- vfold_cv(samoa, v = 10)
samoa_folds |> head(3)


## -----------------------------------------------------------------------------
#| label: k-fold-cross-validation-2
cv_rmse <- function(degree) {
  map_dbl(samoa_folds$splits, \(s) {
    fit <- lm(yield ~ poly(year, degree),
              data = analysis(s))
    held_out <- assessment(s)
    sqrt(mean((held_out$yield -
               predict(fit, held_out))^2))
  }) |> mean()
}
cv_rmse(1)
cv_rmse(3)


## -----------------------------------------------------------------------------
#| label: training-error-versus
#| fig-width: 6
#| fig-height: 4.5
train_rmse <- function(degree) {
  fit <- lm(yield ~ poly(year, degree), data = samoa)
  sqrt(mean(residuals(fit)^2))
}
errors <- tibble(degree = 1:10) |>
  mutate(training = map_dbl(degree, train_rmse),
         `cross-validation` = map_dbl(degree, cv_rmse)) |>
  pivot_longer(-degree, names_to = "error",
               values_to = "rmse")
ggplot(errors, aes(x = degree, y = rmse, colour = error)) +
  geom_point() + geom_line() +
  scale_x_continuous(breaks = 1:10)


## -----------------------------------------------------------------------------
#| label: time-series-models
# example code

