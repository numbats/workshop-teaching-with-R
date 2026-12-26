# WHO tuberculosis notifications, from the WHO Global Tuberculosis Programme
# https://www.who.int/teams/global-tuberculosis-programme/data
# The full file (all countries, downloaded 2023-08-21) is kept in data/extra/.
# This script keeps the Pacific island countries and territories, the total
# number of new and relapse cases (c_newinc), and the counts by sex and age
# group (newrel_*, recorded from 2013).
library(readr)
library(dplyr)

pacific <- c("ASM", "COK", "FJI", "PYF", "GUM", "KIR", "MHL", "FSM", "NRU",
             "NCL", "NIU", "MNP", "PLW", "PNG", "WSM", "SLB", "TKL", "TON",
             "TUV", "VUT", "WLF")

tb <- read_csv("data/extra/TB_notifications_2023-08-21.csv") |>
  filter(iso3 %in% pacific) |>
  select(country, iso3, year, c_newinc,
         matches("^newrel_[mf](014|1524|2534|3544|4554|5564|65)$"))

write_csv(tb, "data/who-tb-pacific.csv")
