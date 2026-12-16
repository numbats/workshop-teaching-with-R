## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: grammar-graphics
# example code


## -----------------------------------------------------------------------------
#| label: plotting-quantitative-variables-histograms
# example code


## -----------------------------------------------------------------------------
#| label: plotting-categorical-variables-bar
# example code


## -----------------------------------------------------------------------------
#| label: time-series
# example code


## -----------------------------------------------------------------------------
#| label: making-maps
# example code


## -----------------------------------------------------------------------------
#| label: polishing-plots
# example code


## -----------------------------------------------------------------------------
#| label: making-tables-presentation
#| echo: false
disease_10yr <- read_csv("data/dengue-zika-typhoid.csv") |>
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

