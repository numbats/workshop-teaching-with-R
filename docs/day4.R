## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: relative-paths-here
#| code-fold: false
here::here("data", "samoa-rugby.csv")


## -----------------------------------------------------------------------------
#| label: chunk-options-action
#| message: true
#| code-fold: false
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))


## -----------------------------------------------------------------------------
#| label: chunk-options-action-2
#| message: false
#| code-fold: false
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))


## -----------------------------------------------------------------------------
#| label: fig-samoa-yield
#| fig-cap: "Crop yield in Samoa, 1961-2024."
#| fig-width: 6
#| fig-height: 3.5
samoa <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE) |>
  filter(country == "Samoa")
ggplot(samoa, aes(x = year, y = yield)) +
  geom_line(colour = "#027EB6")


## -----------------------------------------------------------------------------
#| label: formatting-numbers-inline
#| code-fold: false
total_games <- sum(rugby$played)
win_rate <- sum(rugby$won) / total_games
win_rate


## -----------------------------------------------------------------------------
#| label: fig-rugby-two
#| fig-cap: "Manu Samoa's test record."
#| fig-subcap:
#|   - "Games played"
#|   - "Percentage won"
#| layout-ncol: 2
#| fig-width: 4
#| fig-height: 4
ggplot(rugby, aes(x = played)) +
  geom_histogram(binwidth = 5)
ggplot(rugby, aes(x = win_pct)) +
  geom_histogram(binwidth = 10)


## -----------------------------------------------------------------------------
#| label: tbl-top-opponents
#| tbl-cap: "Manu Samoa's most frequent opponents."
rugby |>
  arrange(desc(played)) |>
  select(opponent, played, won, win_pct) |>
  head(5) |>
  knitr::kable(digits = 0)


## -----------------------------------------------------------------------------
#| label: citations
#| code-fold: false
toBibtex(citation("ggplot2"))


## -----------------------------------------------------------------------------
#| label: code-beside-output
#| output-location: column
#| code-fold: false
#| code-line-numbers: "3"
#| fig-width: 6
#| fig-height: 4
ggplot(samoa, aes(x = year, y = yield)) +
  geom_point(colour = "grey50") +
  geom_smooth(se = FALSE, colour = "#027EB6")


## -----------------------------------------------------------------------------
#| label: renv-worth-teaching
#| code-fold: false
#| output-location: column
sessionInfo()$R.version$version.string
packageVersion("ggplot2")


## -----------------------------------------------------------------------------
#| label: solution-exercise-1
#| code-fold: false
#| comment: ""
print(toBibtex(citation("ggplot2")))

