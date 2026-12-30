## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: todays-data
library(ggdibbler)
library(distributional)
disease <- read_csv(here::here("data", "dengue-zika-typhoid.csv")) |>
  filter(measure_name == "Incidence") |>
  select(country = location_name, sex = sex_name, age = age_name,
         disease = cause_name, year, rate = val, lower, upper) |>
  mutate(rate_dist = dist_lognormal(log(rate),
           (log(upper) - log(lower)) / (2 * 1.96)))
crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE)
tb <- read_csv(here::here("data", "who-tb-pacific.csv"))
tb_pacific <- tb |>
  filter(year >= 2013) |>
  select(country, year, starts_with("newrel")) |>
  pivot_longer(starts_with("newrel"), names_to = c("sex", "age"),
               names_pattern = "newrel_(.)(.*)", values_to = "count") |>
  mutate(sex = if_else(sex == "m", "male", "female"),
         age = fct_recode(age, "0-14" = "014", "15-24" = "1524",
           "25-34" = "2534", "35-44" = "3544", "45-54" = "4554",
           "55-64" = "5564", "65+" = "65")) |>
  filter(sum(count, na.rm = TRUE) > 0, .by = c(country, year)) |>
  filter(n_distinct(year) == 9, .by = country) |>
  summarise(count = sum(count, na.rm = TRUE), .by = c(year, sex, age))


## -----------------------------------------------------------------------------
#| label: adding-interactivity-plots
#| fig-width: 12
#| fig-height: 5
yield_lines <- ggplot(crop_yield,
    aes(x = year, y = yield, group = country,
        text = paste(country, year, round(yield)))) +
  geom_line(colour = "grey50") +
  scale_y_log10()
plotly::ggplotly(yield_lines, tooltip = "text",
                 width = 1100, height = 450)


## -----------------------------------------------------------------------------
#| label: including-uncertainty-why
#| fig-width: 6
#| fig-height: 3.5
typhoid <- disease |>
  filter(disease == "Typhoid and paratyphoid", year == 2023,
         age == "<20 years", country != "Australia")
ggplot(typhoid, aes(x = rate, y = country, colour = sex)) +
  geom_point(size = 3, position = position_dodge(width = 0.5)) +
  labs(x = "Incidence per 100,000", y = NULL)


## -----------------------------------------------------------------------------
#| label: including-uncertainty-why-2
#| fig-width: 6
#| fig-height: 3.5
set.seed(1)
ggplot(typhoid, aes(x = rate_dist, y = country, colour = sex)) +
  geom_point_sample(times = 50, alpha = 0.3,
    position = position_dodge_identity(width = 0.5)) +
  labs(x = "Incidence per 100,000", y = NULL)


## -----------------------------------------------------------------------------
#| label: uncertainty-distribution
disease |>
  select(year, rate, lower, upper, rate_dist) |>
  head(4)


## -----------------------------------------------------------------------------
#| label: ways-show-uncertainty
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
dengue_samoa <- disease |>
  filter(disease == "Dengue", country == "Samoa",
         sex == "Female", age == "<20 years")
ggplot(dengue_samoa, aes(x = year, y = rate)) +
  geom_line(colour = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: ways-show-uncertainty-2
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
ggplot(dengue_samoa, aes(x = year, y = rate)) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              fill = "#027EB6", alpha = 0.25) +
  geom_line(colour = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: ways-show-uncertainty-3
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
set.seed(2)
ggplot(dengue_samoa, aes(x = year, y = rate_dist)) +
  geom_line_sample(times = 30, alpha = 0.2, colour = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: ways-show-uncertainty-4
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
set.seed(3)
ggplot(dengue_samoa, aes(x = year, y = rate_dist)) +
  geom_point_sample(times = 30, alpha = 0.2, colour = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: uncertain-bar-charts
#| fig-width: 6
#| fig-height: 4.5
set.seed(4)
disease |>
  filter(disease == "Dengue", year == 2023,
         sex == "Female", age == "<20 years") |>
  ggplot(aes(x = fct_reorder(country, rate), y = rate_dist)) +
  geom_col_sample(times = 30, alpha = 0.1,
                  position = "identity_identity",
                  fill = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: pattern-real-lineups
#| fig-width: 12
#| fig-height: 5
#| out-width: 80%
samoa_yield <- crop_yield |> filter(country == "Samoa")
set.seed(911)
samoa_lineup <- nullabor::lineup(nullabor::null_permute("yield"),
                                 samoa_yield, n = 12, pos = 8)
ggplot(samoa_lineup, aes(x = year, y = yield)) +
  geom_point(size = 0.8) +
  facet_wrap(~.sample, ncol = 6) +
  theme(axis.text = element_blank(), axis.title = element_blank())


## -----------------------------------------------------------------------------
#| label: creating-effective-plots
#| fig-width: 7
#| fig-height: 4.5
#| out-width: 85%
set.seed(1113)
tb_fiji <- tb |> filter(country == "Fiji", year >= 1990)
fiji_lineup <- nullabor::lineup(nullabor::null_permute("c_newinc"),
                                tb_fiji, n = 12, pos = 3)
ggplot(fiji_lineup, aes(x = year, y = c_newinc)) +
  geom_point(size = 0.8) +
  facet_wrap(~.sample, ncol = 4) +
  theme(axis.text = element_blank(), axis.title = element_blank())


## -----------------------------------------------------------------------------
#| label: creating-effective-plots-2
#| fig-width: 7
#| fig-height: 4.5
#| out-width: 85%
ggplot(fiji_lineup, aes(x = year, y = c_newinc)) +
  geom_point(size = 0.8, colour = "grey60") +
  geom_smooth(se = FALSE, colour = "#027EB6", span = 0.6) +
  facet_wrap(~.sample, ncol = 4) +
  theme(axis.text = element_blank(), axis.title = element_blank())


## -----------------------------------------------------------------------------
#| label: longitudinal-data-many
#| fig-width: 6
#| fig-height: 4.5
tb_ts <- tb |>
  filter(year >= 1990, c_newinc > 0) |>
  as_tsibble(key = country, index = year)
ggplot(tb_ts, aes(x = year, y = c_newinc, group = country)) +
  geom_line(alpha = 0.6) +
  scale_y_log10() +
  labs(x = NULL, y = "TB cases")


## -----------------------------------------------------------------------------
#| label: summarise-each-series
tb_slopes <- tb_ts |>
  as_tibble() |>
  filter(c_newinc > 0) |>
  summarise(slope = coef(lm(log10(c_newinc) ~ year))[2],
            n = n(), .by = country) |>
  filter(n >= 10) |>
  arrange(slope)
tb_slopes |> head(3)
tb_slopes |> tail(3)


## -----------------------------------------------------------------------------
#| label: summarise-each-series-2
#| fig-width: 6
#| fig-height: 4.5
tb_ts |>
  left_join(tb_slopes, by = "country") |>
  filter(!is.na(slope)) |>
  ggplot(aes(x = year, y = c_newinc, group = country,
             colour = slope > 0)) +
  geom_line() +
  scale_y_log10() +
  scale_colour_manual(values = c("grey60", "#D93F00"),
                      labels = c("falling", "rising")) +
  labs(x = NULL, y = "TB cases", colour = NULL)


## -----------------------------------------------------------------------------
#| label: brolgar-browsing-longitudinal
#| fig-width: 14
#| fig-height: 5
#| out-width: 90%
library(brolgar)
set.seed(2019)
ggplot(wages, aes(x = xp, y = ln_wages, group = id)) +
  geom_line(alpha = 0.7) +
  facet_sample(n_per_facet = 5, n_facets = 12) +
  labs(x = "Years of experience", y = "Wages (log)")


## -----------------------------------------------------------------------------
#| label: brolgar-find-typical
wages_slope <- key_slope(wages, ln_wages ~ xp)
wages_near <- wages_slope |>
  keys_near(key = id, var = .slope_xp,
            funs = l_three_num)
wages_near


## -----------------------------------------------------------------------------
#| label: brolgar-find-typical-2
#| fig-width: 6
#| fig-height: 4.5
wages_near |>
  left_join(wages, by = "id") |>
  ggplot(aes(x = xp, y = ln_wages,
             group = id, colour = stat)) +
  geom_line() +
  labs(x = "Years of experience", y = "Wages (log)")


## -----------------------------------------------------------------------------
#| label: accessibility-colour-vision
#| fig-width: 12
#| fig-height: 4
#| out-width: 80%
okabe_ito <- c("#D55E00", "#0072B2", "#009E73", "#CC79A7",
               "#E69F00", "#56B4E9", "#F0E442")
default_hue <- scales::hue_pal()(7)
colorspace::swatchplot(
  "ggplot2 default" = rbind(normal = default_hue,
    deuteranopia = colorspace::deutan(default_hue)),
  "Okabe-Ito (these slides)" = rbind(normal = okabe_ito,
    deuteranopia = colorspace::deutan(okabe_ito)),
  off = c(0, 0))


## -----------------------------------------------------------------------------
#| label: check-plots
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age <- ggplot(tb_pacific, aes(x = year, y = count, colour = age)) +
  geom_point() + geom_line() +
  facet_wrap(~sex, ncol = 2)
tb_age + scale_colour_manual(
  values = colorspace::deutan(scales::hue_pal()(7)))


## -----------------------------------------------------------------------------
#| label: check-plots-2
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age + scale_colour_manual(
  values = colorspace::deutan(colorspace::sequential_hcl(7, "Viridis")))


## -----------------------------------------------------------------------------
#| label: check-plots-3
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age +
  geom_text(data = filter(tb_pacific, year == max(year)),
            aes(label = age), hjust = -0.2, size = 3.5) +
  scale_colour_manual(
    values = colorspace::deutan(colorspace::sequential_hcl(7, "Viridis"))) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.2))) +
  theme(legend.position = "none")


## -----------------------------------------------------------------------------
#| label: accessibility-alt-text
#| fig-width: 6
#| fig-height: 3.5
#| fig-alt: "Line plot of dengue incidence per 100,000 for females under 20 in Samoa, 1990 to 2023. Incidence is low, around 25, in most years, with outbreaks in 1996 (about 5,900), 2000 to 2001 (about 1,000), and 2008 (about 3,000). A shaded band shows the 95% uncertainty interval, which is widest during the outbreaks."
#| code-fold: false
ggplot(dengue_samoa, aes(x = year, y = rate)) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              fill = "#027EB6", alpha = 0.25) +
  geom_line(colour = "#027EB6") +
  labs(x = NULL, y = "Incidence per 100,000")


## -----------------------------------------------------------------------------
#| label: solutions-exercises-1
#| eval: false
# p <- ggplot(crop_yield,
#     aes(x = year, y = yield, colour = country)) +
#   geom_line() +
#   scale_y_log10()
# plotly::ggplotly(p)


## -----------------------------------------------------------------------------
#| label: solutions-exercises-2
#| eval: false
# disease |>
#   filter(disease == "Dengue", year == 2023,
#          sex == "Male", age == "<20 years") |>
#   ggplot(aes(x = rate_dist, y = fct_reorder(country, rate))) +
#   geom_point_sample(times = 50, alpha = 0.3) +
#   labs(x = "Incidence per 100,000", y = NULL)


## -----------------------------------------------------------------------------
#| label: solutions-exercises-3
#| eval: false
# tb_samoa <- tb |> filter(country == "Samoa")
# samoa_tb_lineup <- nullabor::lineup(
#   nullabor::null_permute("c_newinc"), tb_samoa, n = 12)
# ggplot(samoa_tb_lineup, aes(x = year, y = c_newinc)) +
#   geom_point() +
#   facet_wrap(~.sample, ncol = 4) +
#   theme(axis.text = element_blank(), axis.title = element_blank())
# # lineup() prints a decrypt() message: run it to find the real data

