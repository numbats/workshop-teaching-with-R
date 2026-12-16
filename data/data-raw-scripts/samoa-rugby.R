# Samoa national rugby union team: record against recent opponents
# Source: Wikipedia, "Samoa national rugby union team", licensed CC BY-SA 4.0
# https://en.wikipedia.org/wiki/Samoa_national_rugby_union_team
# Run from the workshop folder; writes data/samoa-rugby-opponents.csv

library(rvest)    # read_html(), html_elements(), html_table()
library(purrr)    # map(), walk2()
library(dplyr)    # rename_with(), rename(), mutate(), filter(), across(), if_any(), glimpse()
library(stringr)  # str_*() functions
library(readr)    # parse_number(), write_csv()

url <- "https://en.wikipedia.org/wiki/Samoa_national_rugby_union_team"
page <- read_html(url)

# All the formatted tables on the page
tables <- page |> html_elements("table.wikitable")
length(tables)

# Check which table is which: print the column names of each
tables |>
  map(\(t) names(html_table(t))) |>
  walk2(seq_along(tables), \(nm, i) cat(i, ":", paste(nm, collapse = " | "), "\n"))

# Table 2: statistics against recent opponents
# (change the number if the page layout changes)
raw <- tables[[2]] |> html_table()
raw

# Clean it up:
# - simple, lower case column names, without footnote markers like [1]
# - first column is the opponent
# - drop the totals row and any repeated header rows
# - turn "62.5%", "1,234", "+12" and "−12" (a unicode minus) into numbers
samoa_opponents <- raw |>
  rename_with(\(x) x |>
    str_remove_all("\\[.*?\\]") |>
    str_to_lower() |>
    str_replace_all("%", "pct") |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove("^_|_$")) |>
  rename(opponent = 1) |>
  mutate(opponent = opponent |>
           str_remove_all("\\[.*?\\]") |>
           str_squish()) |>
  filter(!str_detect(opponent, regex("^total", ignore_case = TRUE))) |>
  mutate(across(-opponent, \(x) x |>
           as.character() |>
           str_remove_all("\\[.*?\\]|%|,") |>
           str_replace_all("−|–", "-") |>
           parse_number())) |>
  filter(if_any(-opponent, \(x) !is.na(x)))

samoa_opponents
glimpse(samoa_opponents)

# Save, with the date it was taken, since the page is updated after each match
write_csv(samoa_opponents, "data/samoa-rugby.csv")
writeLines(
  c("Samoa national rugby union team: record against recent opponents",
    paste("Source:", url),
    "Licence: CC BY-SA 4.0 (Wikipedia)",
    paste("Downloaded:", Sys.Date())),
  "data/samoa-rugby-source.txt")
