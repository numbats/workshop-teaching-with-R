## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: fig-samoa-yield
#| fig-cap: "Crop yield in Samoa, 1961-2024."
#| fig-width: 6
#| fig-height: 3.5
samoa <- read_csv("data/spc-climate-change.csv") |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE) |>
  filter(country == "Samoa")
ggplot(samoa, aes(x = year, y = yield)) +
  geom_line(colour = "#027EB6")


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
#| label: citations
#| code-fold: false
toBibtex(citation("ggplot2"))


## -----------------------------------------------------------------------------
#| label: relative-paths-here
#| code-fold: false
here::here("data", "samoa-rugby.csv")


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

