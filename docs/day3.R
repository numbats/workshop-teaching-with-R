## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: todays-data
crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE)
inat <- read_csv(here::here("data", "samoa-inat.csv"))
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
economy_jobs <- read_csv(
  here::here("data", "SBS-employment-industry-n.csv")) |>
  select(freq = FREQ, industry = INDUSTRY,
         period = TIME_PERIOD, employed = OBS_VALUE)


## -----------------------------------------------------------------------------
#| label: new-data-set-tb
tb <- read_csv(here::here("data", "who-tb-pacific.csv"))
tb_sexage <- tb |>
  filter(year >= 2013) |>
  select(country, year, starts_with("newrel")) |>
  pivot_longer(starts_with("newrel"),
               names_to = c("sex", "age"),
               names_pattern = "newrel_(.)(.*)",
               values_to = "count") |>
  mutate(sex = if_else(sex == "m", "male", "female"),
         age = fct_recode(age, "0-14" = "014", "15-24" = "1524",
           "25-34" = "2534", "35-44" = "3544", "45-54" = "4554",
           "55-64" = "5564", "65+" = "65")) |>
  filter(sum(count, na.rm = TRUE) > 0, .by = c(country, year)) |>
  filter(n_distinct(year) == 9, .by = country)
tb_sexage |> head(4)


## -----------------------------------------------------------------------------
#| label: grammar-graphics
#| fig-width: 7
#| fig-height: 4
samoa_yield <- crop_yield |>
  filter(country == "Samoa")
p <- ggplot(samoa_yield, aes(x = year, y = yield))
p


## -----------------------------------------------------------------------------
#| label: grammar-graphics-2
#| fig-width: 7
#| fig-height: 4
p + geom_point()


## -----------------------------------------------------------------------------
#| label: grammar-graphics-3
#| fig-width: 7
#| fig-height: 4
p + geom_point() +
  geom_smooth(se = FALSE)


## -----------------------------------------------------------------------------
#| label: grammar-graphics-4
#| fig-width: 7
#| fig-height: 4
p + geom_point() +
  geom_smooth(se = FALSE) +
  scale_y_continuous("Yield (kg per hectare)",
                     labels = scales::label_comma()) +
  xlab(NULL)


## -----------------------------------------------------------------------------
#| label: mapping-variables-some
#| echo: false
vis_spacing <- 'style="padding-left:10px;"'


## -----------------------------------------------------------------------------
#| label: one-quantitative-variable
#| fig-width: 10
#| fig-height: 3.5
#| out-width: 80%
ggplot(crop_yield, aes(x = yield)) +
  geom_histogram(binwidth = 1000)


## -----------------------------------------------------------------------------
#| label: one-quantitative-variable-2
#| fig-width: 10
#| fig-height: 3.5
#| out-width: 80%
ggplot(crop_yield, aes(x = yield)) +
  geom_density(fill = "#027EB6", alpha = 0.5)


## -----------------------------------------------------------------------------
#| label: one-quantitative-variable-3
#| fig-width: 10
#| fig-height: 3.5
#| out-width: 80%
ggplot(crop_yield, aes(x = yield)) +
  geom_histogram(bins = 40) +
  scale_x_log10(labels = scales::label_comma())


## -----------------------------------------------------------------------------
#| label: comparing-distributions-across
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
yield_plot <- crop_yield |>
  mutate(country = fct_reorder(country, yield)) |>
  ggplot(aes(x = country, y = yield)) +
  scale_y_log10(labels = scales::label_comma()) +
  coord_flip() + xlab(NULL)
yield_plot + geom_boxplot()


## -----------------------------------------------------------------------------
#| label: comparing-distributions-across-2
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
yield_plot + geom_violin(fill = "#027EB6", alpha = 0.5)


## -----------------------------------------------------------------------------
#| label: comparing-distributions-across-3
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
yield_plot + ggbeeswarm::geom_quasirandom(size = 0.8)


## -----------------------------------------------------------------------------
#| label: comparing-distributions-across-4
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 85%
yield_plot + lvplot::geom_lv(fill = "#027EB6")


## -----------------------------------------------------------------------------
#| label: one-categorical-variable
#| fig-width: 6
#| fig-height: 5
inat |>
  mutate(class = fct_lump_n(class, 8)) |>
  ggplot(aes(y = class)) +
  geom_bar() + ylab(NULL)


## -----------------------------------------------------------------------------
#| label: one-categorical-variable-2
#| fig-width: 6
#| fig-height: 5
inat |>
  mutate(class = fct_lump_n(class, 8) |>
           fct_infreq() |> fct_rev()) |>
  ggplot(aes(y = class)) +
  geom_bar() + ylab(NULL)


## -----------------------------------------------------------------------------
#| label: pie-charts
#| fig-width: 5
#| fig-height: 4
inat_top <- inat |>
  mutate(class = fct_lump_n(class, 5) |> fct_infreq())
ggplot(inat_top, aes(x = "", fill = class)) +
  geom_bar(width = 1) +
  coord_polar(theta = "y") +
  theme_void()


## -----------------------------------------------------------------------------
#| label: pie-charts-2
#| fig-width: 5
#| fig-height: 4
ggplot(inat_top, aes(x = class)) +
  geom_bar() + xlab(NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))


## -----------------------------------------------------------------------------
#| label: two-categorical-variables
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_2021 <- tb_sexage |>
  filter(year == 2021) |>
  summarise(count = sum(count, na.rm = TRUE), .by = c(sex, age))
ggplot(tb_2021, aes(x = age, y = count, fill = sex)) +
  geom_col(position = "dodge")


## -----------------------------------------------------------------------------
#| label: two-categorical-variables-2
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
ggplot(tb_2021, aes(x = age, y = count, fill = sex)) +
  geom_col(position = "fill") + ylab("proportion")


## -----------------------------------------------------------------------------
#| label: two-categorical-variables-3
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
ggplot(tb_2021) +
  ggmosaic2::geom_mosaic(aes(x = ggmosaic2::product(sex, age),
                             fill = sex, weight = count)) +
  labs(x = "age", y = "sex") +
  theme(legend.position = "none")


## -----------------------------------------------------------------------------
#| label: proximity
#| fig-width: 7
#| fig-height: 5
tb_pacific <- tb_sexage |>
  filter(age != "0-14") |>
  summarise(count = sum(count, na.rm = TRUE),
            .by = c(year, sex, age))
ggplot(tb_pacific, aes(x = year, y = count, colour = sex)) +
  geom_point() + geom_line() +
  facet_wrap(~age, ncol = 3) +
  scale_x_continuous(breaks = seq(2013, 2021, 4)) +
  ggtitle("Arrangement A")


## -----------------------------------------------------------------------------
#| label: proximity-2
#| fig-width: 7
#| fig-height: 5
ggplot(tb_pacific, aes(x = year, y = count, colour = age)) +
  geom_point() + geom_line() +
  facet_wrap(~sex, ncol = 2) +
  scale_colour_discrete_sequential(palette = "Viridis") +
  scale_x_continuous(breaks = seq(2013, 2021, 4)) +
  ggtitle("Arrangement B")


## -----------------------------------------------------------------------------
#| label: help-reader-compare
#| fig-width: 14
#| fig-height: 5.5
#| out-width: 90%
crop_yield |>
  mutate(country = fct_reorder(country, yield, .desc = TRUE)) |>
  ggplot(aes(x = year, y = yield)) +
  geom_line(data = rename(crop_yield, other = country),
            aes(group = other), colour = "grey85") +
  geom_line(colour = "#027EB6", linewidth = 1) +
  facet_wrap(~country, ncol = 8, labeller = label_wrap_gen(12)) +
  scale_y_log10(labels = scales::label_comma()) +
  scale_x_continuous(breaks = c(1970, 2010))


## -----------------------------------------------------------------------------
#| label: pre-attentive-what
#| fig-width: 4
#| fig-height: 4
#| out-width: 70%
set.seed(209)
odd <- tibble(x = runif(100), y = runif(100),
              group = sample(c("A", rep("B", 99))))
ggplot(odd, aes(x, y, shape = group)) +
  geom_point(size = 3) +
  theme_void() + theme(legend.position = "none")


## -----------------------------------------------------------------------------
#| label: pre-attentive-what-2
#| fig-width: 4
#| fig-height: 4
#| out-width: 70%
set.seed(454)
odd <- tibble(x = runif(100), y = runif(100),
              group = sample(c("A", rep("B", 99))))
ggplot(odd, aes(x, y, colour = group)) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("#D93F00", "grey60")) +
  theme_void() + theme(legend.position = "none")


## -----------------------------------------------------------------------------
#| label: colour-palettes-match
#| fig-width: 8
#| fig-height: 3.5
swatch <- function(fill, scale, title) {
  ggplot(tibble(x = 1:7, fill = fill), aes(x, 1, fill = fill)) +
    geom_tile() + geom_text(aes(label = fill)) +
    scale + ggtitle(title) +
    theme_void() + theme(legend.position = "none")
}
islands <- c("Upolu", "Savai'i", "Manono", "Apolima",
             "Tutuila", "Tongatapu", "Viti Levu")
swatch(islands, scale_fill_discrete_qualitative(palette = "Dark 3"),
       "qualitative") /
swatch(1:7, scale_fill_continuous_sequential(palette = "Blues 3"),
       "sequential") /
swatch(-3:3, scale_fill_continuous_diverging(palette = "Blue-Red 3"),
       "diverging")


## -----------------------------------------------------------------------------
#| label: rainbows-skewed-values
#| fig-width: 10
#| fig-height: 5
yield_tiles <- ggplot(crop_yield,
    aes(x = year, y = country, fill = yield)) +
  geom_tile() + ylab(NULL)
yield_tiles +
  scale_fill_gradientn(colours = rainbow(7))


## -----------------------------------------------------------------------------
#| label: rainbows-skewed-values-2
#| fig-width: 10
#| fig-height: 5
yield_tiles +
  scale_fill_continuous_sequential(palette = "Greens 3")


## -----------------------------------------------------------------------------
#| label: rainbows-skewed-values-3
#| fig-width: 10
#| fig-height: 5
crop_yield |>
  mutate(country = fct_reorder(country, yield)) |>
  ggplot(aes(x = year, y = country, fill = yield)) +
  geom_tile() + ylab(NULL) +
  scale_fill_continuous_sequential(palette = "Greens 3",
    transform = "log10", labels = scales::label_comma())


## -----------------------------------------------------------------------------
#| label: order-categories-statistic
#| fig-width: 6
#| fig-height: 4.5
yield_2024 <- crop_yield |> filter(year == 2024)
ggplot(yield_2024, aes(x = yield, y = country)) +
  geom_point(size = 3, colour = "#027EB6") +
  ylab(NULL)


## -----------------------------------------------------------------------------
#| label: order-categories-statistic-2
#| fig-width: 6
#| fig-height: 4.5
ggplot(yield_2024,
       aes(x = yield, y = fct_reorder(country, yield))) +
  geom_point(size = 3, colour = "#027EB6") +
  ylab(NULL)


## -----------------------------------------------------------------------------
#| label: calculation-reader
#| fig-width: 5
#| fig-height: 5
#| out-width: 75%
yield_change <- crop_yield |>
  filter(year %in% c(2004, 2024)) |>
  pivot_wider(names_from = year, names_prefix = "y",
              values_from = yield)
ggplot(yield_change, aes(x = y2004, y = y2024)) +
  geom_abline(colour = "grey70") +
  geom_point(size = 3, colour = "#027EB6") +
  scale_x_log10() + scale_y_log10() +
  theme(aspect.ratio = 1)


## -----------------------------------------------------------------------------
#| label: calculation-reader-2
#| fig-width: 6
#| fig-height: 5
#| out-width: 80%
yield_change |>
  mutate(change = 100 * (y2024 - y2004) / y2004,
         country = fct_reorder(country, change)) |>
  ggplot(aes(x = change, y = country)) +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_point(size = 3, colour = "#027EB6") +
  labs(x = "Change in yield, 2004 to 2024 (%)", y = NULL)


## -----------------------------------------------------------------------------
#| label: aspect-ratio
#| fig-width: 10
#| fig-height: 5
jobs_total <- economy_jobs |>
  filter(freq == "Q", industry == "_T") |>
  mutate(quarter = yearquarter(period)) |>
  as_tsibble(index = quarter)
jobs_plot <- ggplot(jobs_total, aes(x = quarter, y = employed)) +
  geom_line() + geom_point() +
  scale_y_continuous("People employed",
                     labels = scales::label_comma()) +
  xlab(NULL)
jobs_plot + theme(aspect.ratio = 1.2)


## -----------------------------------------------------------------------------
#| label: aspect-ratio-2
#| fig-width: 10
#| fig-height: 5
jobs_plot + theme(aspect.ratio = 0.35)


## -----------------------------------------------------------------------------
#| label: making-maps-sf
samoa_map <- rnaturalearth::ne_countries(
  scale = 50, country = "Samoa",
  returnclass = "sf")
samoa_map |> select(name, geometry)


## -----------------------------------------------------------------------------
#| label: making-maps-sf-2
#| fig-width: 7
#| fig-height: 4.5
ggplot() +
  geom_sf(data = samoa_map, fill = "grey90") +
  geom_point(data = inat,
    aes(x = decimalLongitude, y = decimalLatitude,
        colour = fct_lump_n(kingdom, 2)),
    alpha = 0.5, size = 1) +
  labs(x = NULL, y = NULL, colour = "kingdom") +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank())


## -----------------------------------------------------------------------------
#| label: choropleth-map
pacific_map <- rnaturalearth::ne_countries(
    scale = 50, returnclass = "sf") |>
  filter(subregion %in%
    c("Melanesia", "Micronesia", "Polynesia")) |>
  select(country = name_long) |>
  st_shift_longitude()
pacific_yield <- yield_2024 |>
  mutate(country = case_when(
    country == "Micronesia, Federated State of" ~
      "Federated States of Micronesia",
    country == "Naoero" ~ "Nauru",
    .default = country)) |>
  right_join(pacific_map, by = "country") |>
  st_as_sf()


## -----------------------------------------------------------------------------
#| label: choropleth-map-2
#| fig-width: 7
#| fig-height: 4.5
ggplot(pacific_yield) +
  geom_sf(aes(fill = yield), linewidth = 0.1) +
  scale_fill_continuous_sequential(
    palette = "Greens 3", transform = "log10",
    na.value = "grey95")


## -----------------------------------------------------------------------------
#| label: problem-choropleth-maps
#| fig-width: 7
#| fig-height: 4.5
pacific_points <- pacific_yield |>
  filter(!is.na(yield)) |>
  st_point_on_surface()
ggplot() +
  geom_sf(data = pacific_map, fill = "grey90", colour = NA) +
  geom_sf(data = pacific_points, aes(fill = yield),
          shape = 21, size = 6, colour = "grey40") +
  scale_fill_continuous_sequential(
    palette = "Greens 3", transform = "log10")


## -----------------------------------------------------------------------------
#| label: styling-themes
#| fig-width: 14
#| fig-height: 4.5
#| out-width: 90%
samoa_tb <- tb |>
  filter(country == "Samoa") |>
  ggplot(aes(x = year, y = c_newinc)) +
  geom_point(colour = "grey40") +
  geom_smooth(colour = "black", se = FALSE, span = 0.5) +
  labs(x = NULL, y = "TB cases")
(samoa_tb + theme_grey() + ggtitle("theme_grey()")) +
(samoa_tb + theme_minimal() + ggtitle("theme_minimal()")) +
(samoa_tb + ggthemes::theme_tufte() + ggtitle("theme_tufte()"))


## -----------------------------------------------------------------------------
#| label: styling-own-theme
theme_samoa <- function() {
  theme_minimal(base_size = 14) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title.position = "plot",
      plot.title = element_text(face = "bold"),
      legend.position = "bottom")
}


## -----------------------------------------------------------------------------
#| label: styling-own-theme-2
#| fig-width: 6
#| fig-height: 4
samoa_tb + theme_samoa() +
  ggtitle("TB cases in Samoa")


## -----------------------------------------------------------------------------
#| label: styling-colour-palettes
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age <- ggplot(tb_pacific,
    aes(x = year, y = count, colour = age)) +
  geom_point() + geom_line() +
  facet_wrap(~sex, ncol = 2) +
  scale_x_continuous(breaks = seq(2013, 2021, 2))
tb_age


## -----------------------------------------------------------------------------
#| label: styling-colour-palettes-2
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age + scale_colour_discrete_sequential(palette = "Viridis")


## -----------------------------------------------------------------------------
#| label: styling-colour-palettes-3
#| fig-width: 12
#| fig-height: 4
#| out-width: 85%
tb_age + scale_colour_discrete_divergingx(palette = "Zissou 1")


## -----------------------------------------------------------------------------
#| label: arranging-several-plots
#| fig-width: 14
#| fig-height: 5.5
#| out-width: 90%
overview <- tb_sexage |>
  summarise(cases = sum(count, na.rm = TRUE), .by = year) |>
  ggplot(aes(x = year, y = cases)) + geom_col() +
  ggtitle("A: TB cases, 10 countries")
by_sex <- tb_sexage |>
  ggplot(aes(x = year, weight = count, fill = sex)) +
  geom_bar(position = "fill") + ylab("proportion") +
  ggtitle("B: by sex")
by_age <- tb_sexage |>
  ggplot(aes(x = year, weight = count, fill = age)) +
  geom_bar(position = "fill") + ylab("proportion") +
  scale_fill_discrete_sequential(palette = "Viridis") +
  ggtitle("C: by age group")
overview + (by_sex / by_age) + plot_layout(widths = c(2, 1))


## -----------------------------------------------------------------------------
#| label: making-tables-presentation
#| echo: false
disease_10yr <- read_csv(
  here::here("data", "dengue-zika-typhoid.csv")) |>
  filter(measure_name == "Incidence", year >= 2014) |>
  mutate(disease = case_when(
    cause_name == "Typhoid and paratyphoid" ~ "Typhoid",
    cause_name == "Zika virus" ~ "Zika",
    .default = cause_name)) |>
  group_by(country = location_name, disease) |>
  summarise(mean_rate = mean(val), .groups = "drop") |>
  pivot_wider(names_from = disease, values_from = mean_rate) |>
  mutate(country = fct_reorder(country, Dengue, .desc = TRUE)) |>
  arrange(country)


## -----------------------------------------------------------------------------
#| label: making-tables-presentation-2
#| output-location: column
disease_10yr |>
  gt(rowname_col = "country") |>
  fmt_number(columns = c(Dengue, Typhoid, Zika),
             decimals = 1) |>
  tab_header(
    title = "Incidence per 100,000",
    subtitle = "Average of sex and age groups, 2014-2023") |>
  tab_style(
    style = cell_text(weight = "bold"),
    locations = list(
      cells_body(rows = country == "Samoa"),
      cells_stub(rows = country == "Samoa"))) |>
  tab_source_note(
    "Source: Global Burden of Disease Study 2023 (IHME)")


## -----------------------------------------------------------------------------
#| label: plot-1
#| fig-width: 7
#| fig-height: 5
#| out-width: 50%
ggplot(inat, aes(x = "", fill = class)) +
  geom_bar(width = 1) +
  coord_polar(theta = "y") +
  theme_void()


## -----------------------------------------------------------------------------
#| label: plot-1-2
#| fig-width: 7
#| fig-height: 5
#| out-width: 50%
inat |>
  mutate(class = fct_lump_n(class, 10) |>
           fct_infreq() |> fct_rev()) |>
  ggplot(aes(y = class)) +
  geom_bar(fill = "#027EB6") +
  labs(x = "Number of observations", y = NULL)


## -----------------------------------------------------------------------------
#| label: plot-2
#| fig-width: 12
#| fig-height: 5
#| out-width: 75%
ggplot(crop_yield, aes(x = year, y = yield, colour = country)) +
  geom_line() +
  theme(aspect.ratio = 1)


## -----------------------------------------------------------------------------
#| label: plot-2-2
#| fig-width: 14
#| fig-height: 5.5
#| out-width: 90%
crop_yield |>
  mutate(country = fct_reorder(country, yield, .desc = TRUE)) |>
  ggplot(aes(x = year, y = yield)) +
  geom_line(data = rename(crop_yield, other = country),
            aes(group = other), colour = "grey85") +
  geom_line(colour = "#027EB6") +
  facet_wrap(~country, ncol = 8, labeller = label_wrap_gen(12)) +
  scale_y_log10(labels = scales::label_comma()) +
  scale_x_continuous(breaks = c(1970, 2010))


## -----------------------------------------------------------------------------
#| label: plot-3
#| fig-width: 12
#| fig-height: 5
#| out-width: 75%
ggplot(rugby, aes(x = opponent, y = win_pct, fill = opponent)) +
  geom_col() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = "bottom")


## -----------------------------------------------------------------------------
#| label: plot-3-2
#| fig-width: 8
#| fig-height: 7
#| out-width: 50%
rugby |>
  mutate(opponent = fct_reorder(opponent, win_pct)) |>
  ggplot(aes(x = win_pct, y = opponent, size = played)) +
  geom_point(colour = "#027EB6") +
  labs(x = "Games won (%)", y = NULL, size = "Games")


## -----------------------------------------------------------------------------
#| label: plot-4
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 80%
tb_by_sex <- tb_pacific |>
  summarise(count = sum(count), .by = c(year, sex))
(ggplot(filter(tb_by_sex, sex == "female"), aes(year, count)) +
   geom_col() + ggtitle("female")) +
(ggplot(filter(tb_by_sex, sex == "male"), aes(year, count)) +
   geom_col() + ggtitle("male"))


## -----------------------------------------------------------------------------
#| label: plot-4-2
#| fig-width: 10
#| fig-height: 4.5
#| out-width: 65%
ggplot(tb_by_sex, aes(x = year, y = count, colour = sex)) +
  geom_point() + geom_line() +
  ylim(0, NA) +
  labs(x = NULL, y = "TB cases, aged 15 and over")

