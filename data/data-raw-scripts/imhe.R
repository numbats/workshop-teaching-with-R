library(readr)
library(tidyr)
library(dplyr)
library(ggplot2)

imhe <- read_csv("data/IHME-GBD_2023_DATA-9d3cf922-sex-age/IHME-GBD_2023_DATA-9d3cf922-1.csv")

# Basic book-keeping
imhe |>
  count(location_name)
imhe |>
  count(cause_name)
imhe |>
  count(year) |> print(n=35)
imhe |>
  count(sex_name)
imhe |>
  count(age_name)

# Summaries


# Make some plots
imhe |>
  filter(location_name == "Samoa", cause_name == "Dengue") |>
  ggplot(aes(x = year, y = val, colour = sex_name)) +
    geom_line() +
    facet_wrap(~age_name, ncol = 3)