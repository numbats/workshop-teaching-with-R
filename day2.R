## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: todays-data
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
  select(country = `Pacific Island Countries and territories`,
         year = TIME_PERIOD, yield = OBS_VALUE)
inat <- read_csv(here::here("data", "samoa-inat.csv"))
economy_jobs <- read_csv(
  here::here("data", "SBS-employment-industry-n.csv")) |>
  select(freq = FREQ, industry = INDUSTRY,
         period = TIME_PERIOD, employed = OBS_VALUE)


## -----------------------------------------------------------------------------
#| label: vectors-building-block
won <- rugby$won
head(won)
typeof(won)
length(won)


## -----------------------------------------------------------------------------
#| label: vectors-building-block-2
win_pct <- 100 * rugby$won / rugby$played
head(win_pct)


## -----------------------------------------------------------------------------
#| label: types-what-happens
c(1, "a", TRUE)


## -----------------------------------------------------------------------------
#| label: types-what-happens-2
#| warning: true
as.numeric(c("4059", "4,059", "four"))
parse_number("4,059")


## -----------------------------------------------------------------------------
#| label: picking-values-out
rugby$opponent[1:3]
rugby$opponent[-1] |> head(3)


## -----------------------------------------------------------------------------
#| label: picking-values-out-2
rugby$opponent[rugby$played >= 10]


## -----------------------------------------------------------------------------
#| label: missing-values-na
x <- c(4408, NA, 4059)
mean(x)
mean(x, na.rm = TRUE)
sum(is.na(x))


## -----------------------------------------------------------------------------
#| label: lists-container-different
rugby_info <- list(
  name = "rugby",
  rows = nrow(rugby),
  columns = names(rugby),
  source = "Wikipedia")
str(rugby_info)


## -----------------------------------------------------------------------------
#| label: lists-container-different-2
rugby_info[["rows"]]
class(rugby_info[["rows"]])
class(rugby_info["rows"])


## -----------------------------------------------------------------------------
#| label: data-frames-lists-columns
is.list(rugby)
length(rugby)
sapply(rugby, class)


## -----------------------------------------------------------------------------
#| label: data-frames-lists-columns-2
identical(rugby$won, rugby[["won"]])


## -----------------------------------------------------------------------------
#| label: tibbles-data-frames-little
capitals_df <- data.frame(
  country = c("Samoa", "Tonga"),
  capital = c("Apia", "Nuku'alofa"))
capitals_df$cap


## -----------------------------------------------------------------------------
#| label: tibbles-data-frames-little-2
#| warning: true
capitals_tb <- tibble(
  country = c("Samoa", "Tonga"),
  capital = c("Apia", "Nuku'alofa"))
capitals_tb$cap


## -----------------------------------------------------------------------------
#| label: factors-categories-fixed
islands <- c("Upolu", "Savai'i", "Upolu", "Upolu", "Savai'i")
islands_f <- factor(islands,
  levels = c("Upolu", "Savai'i", "Manono", "Apolima"))
islands_f
table(islands_f)


## -----------------------------------------------------------------------------
#| label: factor-traps
factor(c("Upolu", "upolu"),
       levels = c("Upolu", "Savai'i"))


## -----------------------------------------------------------------------------
#| label: factor-traps-2
years_f <- factor(c("2019", "2021", "2023"))
as.numeric(years_f)
as.numeric(as.character(years_f))


## -----------------------------------------------------------------------------
#| label: tsibble-tidy-time-series
economy_jobs_ts <- economy_jobs |>
  filter(freq == "Q") |>
  mutate(quarter = yearquarter(period)) |>
  select(industry, quarter, employed) |>
  as_tsibble(key = industry, index = quarter)
economy_jobs_ts


## -----------------------------------------------------------------------------
#| label: what-tsibble-checks
#| error: true
try({
crop_yield |>
  bind_rows(crop_yield[1, ]) |>
  as_tsibble(key = country, index = year)
})


## -----------------------------------------------------------------------------
#| label: gaps-time-has
crop_yield_ts <- crop_yield |>
  as_tsibble(key = country, index = year)
tsibble::interval(crop_yield_ts)
has_gaps(crop_yield_ts, .full = TRUE) |>
  filter(.gaps)


## -----------------------------------------------------------------------------
#| label: gaps-time-has-2
crop_yield_full <- crop_yield_ts |>
  fill_gaps(.full = TRUE)
nrow(crop_yield_full) - nrow(crop_yield_ts)


## -----------------------------------------------------------------------------
#| label: checking-types-read
#| warning: false
yields <- read_csv(I("country,yield\nSamoa,4059\nTonga,\"4,816\"\nFiji,n/a"),
                   col_types = cols(yield = col_double()))
yields
problems(yields) |> select(row, col, expected, actual)


## -----------------------------------------------------------------------------
#| label: quick-checks-stopifnot
stopifnot(all(rugby$played == rugby$won + rugby$lost + rugby$drawn))


## -----------------------------------------------------------------------------
#| label: quick-checks-stopifnot-2
#| error: true
try({
stopifnot("diff must equal for minus aga" =
            all(rugby$diff == rugby$`for` - rugby$aga))
})


## -----------------------------------------------------------------------------
#| label: rules-validate-package
rugby_rules <- validator(
  games = played == won + lost + drawn,
  points = diff == `for` - aga,
  pct_low = win_pct >= 0,
  pct_high = win_pct <= 100,
  opponent = !is.na(opponent))
rugby_check <- confront(rugby, rugby_rules)
summary(rugby_check)[, 1:5]


## -----------------------------------------------------------------------------
#| label: rows-broke-rule
violating(rugby, rugby_check["points"]) |>
  select(opponent, `for`, aga, diff)


## -----------------------------------------------------------------------------
#| label: rows-broke-rule-2
crop_rules <- validator(
  unique = is_unique(country, year),
  plausible = yield < 50000)
crop_check <- confront(crop_yield, crop_rules)
violating(crop_yield, crop_check["plausible"]) |>
  count(country)


## -----------------------------------------------------------------------------
#| label: control-flow-else
samoa_2024 <- crop_yield |>
  filter(country == "Samoa", year == 2024) |>
  pull(yield)
samoa_2024

if (samoa_2024 > 5000) {
  "high"
} else {
  "low"
}


## -----------------------------------------------------------------------------
#| label: needs-single-true-false
#| error: true
try({
if (crop_yield$yield > 5000) "high" else "low"
})


## -----------------------------------------------------------------------------
#| label: choices-whole-column
crop_yield |>
  filter(year == 2024) |>
  mutate(level = if_else(yield > 5000,
                         "high", "low")) |>
  head(4)


## -----------------------------------------------------------------------------
#| label: choices-whole-column-2
crop_yield |>
  filter(year == 2024) |>
  mutate(level = case_when(
    yield < 3000 ~ "low",
    yield < 8000 ~ "medium",
    .default = "high")) |>
  count(level)


## -----------------------------------------------------------------------------
#| label: loops-doing-same
files <- list.files(here::here("data"), pattern = "\\.csv$",
                    full.names = TRUE)
rows <- integer(length(files))        # make space for the answers
for (i in seq_along(files)) {
  rows[i] <- nrow(read_csv(files[i]))
}
tibble(file = basename(files), rows = rows)


## -----------------------------------------------------------------------------
#| label: same-without-writing
map_int(files, \(f) nrow(read_csv(f)))


## -----------------------------------------------------------------------------
#| label: writing-functions
#| eval: false
# crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
#   select(country = `Pacific Island Countries and territories`,
#          year = TIME_PERIOD, yield = OBS_VALUE)


## -----------------------------------------------------------------------------
#| label: parts-function
pct <- function(x, total) {
  100 * x / total
}
pct(rugby$won, rugby$played) |> head(3)


## -----------------------------------------------------------------------------
#| label: function-pacific-data
read_spc <- function(file) {
  read_csv(file) |>
    select(country = `Pacific Island Countries and territories`,
           year = TIME_PERIOD, value = OBS_VALUE)
}
read_spc(here::here("data", "spc-climate-change.csv"))


## -----------------------------------------------------------------------------
#| label: helpful-errors
#| error: true
try({
read_spc <- function(file) {
  if (!file.exists(file)) {
    stop("Can't find the file ", file)
  }
  read_csv(file) |>
    select(country = `Pacific Island Countries and territories`,
           year = TIME_PERIOD, value = OBS_VALUE)
}
read_spc(here::here("data", "spc.csv"))
})


## -----------------------------------------------------------------------------
#| label: default-arguments-column
count_top <- function(data, var, n = 5) {
  data |>
    count({{ var }}, sort = TRUE) |>
    head(n)
}


## -----------------------------------------------------------------------------
#| label: default-arguments-column-2
count_top(inat, class)
count_top(inat, kingdom, n = 3)


## -----------------------------------------------------------------------------
#| label: s3-same-function
summary(rugby$won)
summary(islands_f)


## -----------------------------------------------------------------------------
#| label: s3-same-function-2
class(islands_f)
unclass(islands_f)


## -----------------------------------------------------------------------------
#| label: s3-generics-methods
summary


## -----------------------------------------------------------------------------
#| label: s3-generics-methods-2
methods(summary) |> head(10)


## -----------------------------------------------------------------------------
#| label: s3-making-own-class
class(rugby_info) <- "dataset_info"

print.dataset_info <- function(x, ...) {
  cat("Data set:", x$name, "\n")
  cat(x$rows, "rows,",
      length(x$columns), "columns\n")
  cat("Source:", x$source, "\n")
  invisible(x)
}


## -----------------------------------------------------------------------------
#| label: s3-making-own-class-2
rugby_info


## -----------------------------------------------------------------------------
#| label: s3-doesnt-check
oops <- structure(list(name = "crop_yield"), class = "dataset_info")
oops


## -----------------------------------------------------------------------------
#| label: s4-formal-classes
setClass("Dataset4",
  slots = c(name = "character", rows = "numeric"),
  validity = function(object) {
    if (object@rows < 0) "rows must be 0 or more"
    else TRUE
  })
rugby_s4 <- new("Dataset4", name = "rugby", rows = 37)
rugby_s4@rows


## -----------------------------------------------------------------------------
#| label: s4-formal-classes-2
#| error: true
try({
new("Dataset4", name = "rugby", rows = "37")
})


## -----------------------------------------------------------------------------
#| label: s4-formal-classes-3
#| error: true
try({
new("Dataset4", name = "rugby", rows = -1)
})


## -----------------------------------------------------------------------------
#| label: s4-methods-bioconductor
setMethod("show", "Dataset4", function(object) {
  cat("<Dataset4>", object@name, "with",
      object@rows, "rows\n")
})
rugby_s4
slotNames(rugby_s4)


## -----------------------------------------------------------------------------
#| label: s7-new-system
Dataset7 <- new_class("Dataset7",
  properties = list(name = class_character,
                    rows = class_numeric),
  validator = function(self) {
    if (length(self@rows) != 1 || self@rows < 0)
      "@rows must be one number, 0 or more"
  })
rugby_s7 <- Dataset7(name = "rugby", rows = 37)
rugby_s7@rows


## -----------------------------------------------------------------------------
#| label: s7-new-system-2
#| error: true
try({
rugby_s7@rows <- -5
})


## -----------------------------------------------------------------------------
#| label: s7-generics-methods
describe <- new_generic("describe", "x")
method(describe, Dataset7) <- function(x) {
  cat(x@name, "has", x@rows, "rows\n")
}
describe(rugby_s7)


## -----------------------------------------------------------------------------
#| label: s7-generics-methods-2
method(print, Dataset7) <- function(x, ...) {
  describe(x)
}
rugby_s7


## -----------------------------------------------------------------------------
#| label: error-message-students
#| error: true
try({
filter(data, year == 2024)
})

