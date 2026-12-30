## ----include = FALSE----------------------------------------------------------
#| label: setup
# Load libraries
source("libraries.R")

# Set up chunk for all slides
source("chunk_options_and_themes.R")


## -----------------------------------------------------------------------------
#| label: reading-csv-file
#| message: true
disease <- read_csv(here::here("data", "dengue-zika-typhoid.csv"))


## -----------------------------------------------------------------------------
#| label: reading-csv-file-2
disease <- read_csv(here::here("data", "dengue-zika-typhoid.csv"),
                col_types = cols(year = col_integer(),
                                 .default = col_guess()))
class(disease$year)


## -----------------------------------------------------------------------------
#| label: reading-only-what-you
inat <- read_csv(here::here("data", "samoa-inat.csv"),
                 col_select = c(class, species, eventDate,
                                decimalLatitude, decimalLongitude))
inat


## -----------------------------------------------------------------------------
#| label: several-files-compressed-files
economy_emp <- read_csv(
  c(here::here("data", "SBS-employment-industry-n.csv"),
    here::here("data", "SBS-employment-industry-index.csv")),
  id = "file")
economy_emp |> count(file, INDICATOR)


## -----------------------------------------------------------------------------
#| label: several-files-compressed-files-2
#| message: true
disease_zip <- read_csv(
  here::here("data", "extra", "IHME-GBD_2023_DATA-9d3cf922-1.zip"))
dim(disease_zip)


## -----------------------------------------------------------------------------
#| label: other-text-formats-tsv
rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
tsv_file <- tempfile(fileext = ".tsv")
write_tsv(rugby, tsv_file)
read_tsv(tsv_file) |> head(3)


## -----------------------------------------------------------------------------
#| label: other-text-formats-tsv-2
fixed <- "Samoa        Apia      1962
Tonga        Nuku'alofa1970
Fiji         Suva      1970"
read_fwf(I(fixed),
         fwf_widths(c(13, 10, 4),
                    c("country", "capital",
                      "independence")))


## -----------------------------------------------------------------------------
#| label: excel-files-rs-own
xl <- readxl::readxl_example("datasets.xlsx")
readxl::excel_sheets(xl)
readxl::read_excel(xl, sheet = "chickwts", n_max = 3)


## -----------------------------------------------------------------------------
#| label: excel-files-rs-own-2
rugby_f <- rugby |>
  mutate(opponent = fct_reorder(opponent, win_pct))
csv_file <- tempfile(fileext = ".csv")
rds_file <- tempfile(fileext = ".rds")
write_csv(rugby_f, csv_file)
write_rds(rugby_f, rds_file)
class(read_csv(csv_file)$opponent)
class(read_rds(rds_file)$opponent)


## -----------------------------------------------------------------------------
#| label: apis-including-databases
#| eval: false
# # URL copied from the Developer API tab
# url <- paste0(
#   "https://stats-sdmx-disseminate.pacificdata.org",
#   "/rest/data/SPC,DF_CLIMATE_CHANGE,1.0/A..WS",
#   "?format=csvfilewithlabels")
# crop_yield_samoa <- read_csv(url)


## -----------------------------------------------------------------------------
#| label: apis-through-r-package
#| eval: false
# library(galah)
# galah_config(atlas = "GBIF",
#              email = Sys.getenv("GBIF_EMAIL"),
#              username = Sys.getenv("GBIF_USER"),
#              password = Sys.getenv("GBIF_PWD"))
# 
# inat <- galah_call() |>
#   filter(country == "WS",   # Samoa
#          datasetKey == "50c9509d-22c7-4a22-a47d-8c48425ef4a7") |>  # iNaturalist
#   collect()
# write_csv(inat, here::here("data", "samoa-inat.csv"))


## -----------------------------------------------------------------------------
#| label: scraping-web-page-rvest
#| eval: false
# library(rvest)
# page <- read_html(
#   "https://en.wikipedia.org/wiki/Samoa_national_rugby_union_team")
# tables <- page |>
#   html_elements("table.wikitable") |>
#   html_table()
# raw <- tables[[2]]   # record against recent opponents


## -----------------------------------------------------------------------------
#| label: databases-dbi-duckdb
con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbWriteTable(con, "inat",
  read_csv(here::here("data", "samoa-inat.csv")))

DBI::dbGetQuery(con, "
  SELECT class, COUNT(*) AS n
  FROM inat
  GROUP BY class
  ORDER BY n DESC
  LIMIT 5")


## -----------------------------------------------------------------------------
#| label: databases-dbi-duckdb-2
inat_db <- tbl(con, "inat")
inat_db |>
  count(class, sort = TRUE) |>
  head(5) |>
  collect()
DBI::dbDisconnect(con)


## -----------------------------------------------------------------------------
#| label: example-data-global-burden
disease <- read_csv(here::here("data", "dengue-zika-typhoid.csv"))
glimpse(disease)


## -----------------------------------------------------------------------------
#| label: whats-data
disease |> count(location_name)


## -----------------------------------------------------------------------------
#| label: whats-data-3
disease |> count(measure_name, metric_name)


## -----------------------------------------------------------------------------
#| label: whats-data-2
disease |> count(cause_name)


## -----------------------------------------------------------------------------
#| label: whats-data-4
disease |> count(sex_name, age_name)


## -----------------------------------------------------------------------------
#| label: tidying-up-columns
disease_tidy <- disease |>
  select(measure = measure_name, country = location_name,
         sex = sex_name, age = age_name, disease = cause_name,
         year, val, lower, upper)
disease_tidy


## -----------------------------------------------------------------------------
#| label: reshaping-data-tidy-form
disease_small <- disease_tidy |>
  filter(country == "Samoa", disease == "Dengue",
         sex == "Female", age == "<20 years",
         year == 2023) |>
  select(year, measure, val)
disease_small


## -----------------------------------------------------------------------------
#| label: reshaping-data-tidy-form-2
disease_small |>
  pivot_wider(names_from = measure,
              values_from = val)


## -----------------------------------------------------------------------------
#| label: long-wide-pivot-wider
disease_wide <- disease_tidy |>
  select(-lower, -upper) |>
  pivot_wider(names_from = measure, values_from = val)
disease_wide


## -----------------------------------------------------------------------------
#| label: wide-long-pivot-longer
disease_wide |>
  pivot_longer(
    cols = c(Deaths, Prevalence, Incidence),
    names_to = "measure",
    values_to = "val")


## -----------------------------------------------------------------------------
#| label: wide-long-pivot-longer-2
disease_tidy |>
  pivot_longer(
    cols = c(val, lower, upper),
    names_to = "estimate",
    values_to = "rate")


## -----------------------------------------------------------------------------
#| label: wide-comparing-sexes-side
disease_sex <- disease_tidy |>
  filter(measure == "Incidence") |>
  select(-lower, -upper) |>
  pivot_wider(names_from = sex, values_from = val) |>
  mutate(ratio = Male / Female)
disease_sex


## -----------------------------------------------------------------------------
#| label: wide-reading-table-people
disease_tidy |>
  filter(country == "Samoa", disease == "Dengue",
         measure == "Incidence", year >= 2016) |>
  select(sex, age, year, val) |>
  mutate(val = round(val)) |>
  arrange(year) |>
  pivot_wider(names_from = year, values_from = val)


## -----------------------------------------------------------------------------
#| label: wrangling-data
disease_clean <- disease_tidy |>
  mutate(
    disease = case_when(
      disease == "Typhoid and paratyphoid" ~ "Typhoid",
      disease == "Zika virus" ~ "Zika",
      .default = disease),
    age = factor(age, levels = c("<20 years", "20+ years")),
    width = upper - lower)
disease_clean |> count(disease, age)


## -----------------------------------------------------------------------------
#| label: summaries-group-summarise
disease_clean |>
  filter(measure == "Incidence", year >= 2014) |>
  group_by(country, disease) |>
  summarise(mean_rate = mean(val), .groups = "drop") |>
  pivot_wider(names_from = disease, values_from = mean_rate)


## -----------------------------------------------------------------------------
#| label: summaries-when-was-it
disease_clean |>
  filter(measure == "Incidence", disease == "Dengue") |>
  group_by(country, age) |>
  slice_max(val, n = 1) |>
  select(country, age, sex, year, val, lower, upper)


## -----------------------------------------------------------------------------
#| label: summaries-counting
disease_clean |>
  filter(disease == "Zika", measure == "Incidence", val > 0) |>
  group_by(country) |>
  summarise(n_years = n_distinct(year),
            first = min(year), last = max(year))


## -----------------------------------------------------------------------------
#| label: making-some-plots-incidence
#| fig-width: 12
#| fig-height: 5.5
#| out-width: 85%
#| fig-alt: "Line plots of dengue incidence per 100,000 on a log scale from 1990 to 2023, one column of panels per country and one row per sex, coloured by age group. Fiji, Samoa and Tonga have sharp epidemic peaks in different years; the lines for the two age groups and two sexes are very similar."
disease_clean |>
  filter(measure == "Incidence", disease == "Dengue") |>
  ggplot(aes(x = year, y = val, colour = age)) +
  geom_line() +
  facet_grid(sex ~ country) +
  scale_y_log10() +
  labs(x = "Year", y = "Incidence per 100,000 (log scale)",
       colour = NULL, title = "Dengue")


## -----------------------------------------------------------------------------
#| label: making-some-plots-showing
#| fig-width: 12
#| fig-height: 5
#| out-width: 85%
#| fig-alt: "Typhoid incidence per 100,000 in Samoa from 1990 to 2023, as lines with shaded uncertainty bands, for females and males, in two panels by age group. Rates fall steadily over time, are higher for under 20s and slightly higher for males, and the bands are widest in the early years."
disease_clean |>
  filter(country == "Samoa", disease == "Typhoid",
         measure == "Incidence") |>
  ggplot(aes(x = year, y = val, ymin = lower, ymax = upper,
             colour = sex, fill = sex)) +
  geom_ribbon(alpha = 0.2, colour = NA) +
  geom_line() +
  facet_wrap(~age) +
  labs(x = "Year", y = "Incidence per 100,000",
       colour = NULL, fill = NULL, title = "Typhoid in Samoa")


## -----------------------------------------------------------------------------
#| label: making-some-plots-wide
#| fig-width: 12
#| fig-height: 5
#| out-width: 85%
#| fig-alt: "Scatter plots of male against female incidence on log scales for dengue and typhoid, coloured by country, with a dashed line where they are equal. Dengue points lie just below the line (lower for males), typhoid points just above it (higher for males), with Australia's typhoid values more scattered."
disease_clean |>
  filter(measure == "Incidence", disease != "Zika") |>
  select(-lower, -upper, -width) |>
  pivot_wider(names_from = sex, values_from = val) |>
  ggplot(aes(x = Female, y = Male, colour = country)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_point(alpha = 0.6) +
  facet_wrap(~disease, scales = "free") +
  scale_x_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  scale_y_log10(labels = scales::label_number(drop0trailing = TRUE)) +
  labs(x = "Female incidence per 100,000",
       y = "Male incidence per 100,000", colour = NULL) +
  theme(aspect.ratio = 1)


## -----------------------------------------------------------------------------
#| label: joining-relational-data
economy_wages <- read_csv(
  here::here("data", "SBS-employment-industry-index.csv")) |>
  select(freq = FREQ, industry = INDUSTRY,
         period = TIME_PERIOD, wage_index = OBS_VALUE)
economy_jobs <- read_csv(
  here::here("data", "SBS-employment-industry-n.csv")) |>
  select(freq = FREQ, industry = INDUSTRY,
         period = TIME_PERIOD, employed = OBS_VALUE)
economy_exports <- read_csv(here::here("data", "SBS-exports.csv")) |>
  filter(FREQ == "A", TRANSFORMATION == "N") |>
  select(commodity = COMMODITY, year = TIME_PERIOD,
         value = OBS_VALUE)


## -----------------------------------------------------------------------------
#| label: keys-what-identifies-row
economy_wages |> count(freq, industry, period) |>
  filter(n > 1)
economy_jobs |> count(freq, industry, period) |>
  filter(n > 1)


## -----------------------------------------------------------------------------
#| label: keys-what-identifies-row-2
economy_jobs |> count(industry) |> head(3)


## -----------------------------------------------------------------------------
#| label: joining-key-left-join
economy_wages_jobs <- economy_wages |>
  left_join(economy_jobs, by = join_by(freq, industry, period))
economy_wages_jobs


## -----------------------------------------------------------------------------
#| label: what-happens-wrong-key
#| warning: true
wrong <- economy_wages |>
  left_join(economy_jobs, by = join_by(industry))
nrow(wrong)


## -----------------------------------------------------------------------------
#| label: lookup-table-adding-industry
#| code-fold: false
industry_names <- tribble(
  ~industry, ~industry_name,
  "_T",      "All industries",
  "A01",     "Crop and animal production",
  "A03",     "Fishing and aquaculture",
  "C10",     "Manufacture of food products",
  "D35",     "Electricity and gas supply",
  "E36",     "Water supply",
  "F",       "Construction",
  "G",       "Wholesale and retail trade",
  "H49TH53", "Transport and storage",
  "I55",     "Accommodation",
  "I56",     "Food and beverage services",
  "J61",     "Telecommunications",
  "K64TK66", "Financial and insurance services",
  "O",       "Public administration",
  "P",       "Education",
  "Q",       "Health and social work")


## -----------------------------------------------------------------------------
#| label: lookup-table-adding-industry-2
economy_jobs |>
  anti_join(industry_names, by = join_by(industry)) |>
  distinct(industry)


## -----------------------------------------------------------------------------
#| label: which-join-inner-join
economy_jobs |>
  filter(freq == "A", period == "2025") |>
  inner_join(industry_names, by = join_by(industry)) |>
  select(industry_name, employed) |>
  arrange(desc(employed))


## -----------------------------------------------------------------------------
#| label: which-join-tables-that
economy_exports_total <- economy_exports |>
  filter(commodity == "_T") |>
  select(year, exports = value)
economy_jobs_total <- economy_jobs |>
  filter(freq == "A", industry == "_T") |>
  select(year = period, employed)


## -----------------------------------------------------------------------------
#| label: which-join-tables-that-2
economy_exports_total |>
  inner_join(economy_jobs_total, by = join_by(year))


## -----------------------------------------------------------------------------
#| label: which-join-tables-that-3
economy_exports_total |>
  left_join(economy_jobs_total, by = join_by(year))


## -----------------------------------------------------------------------------
#| label: four-joins
nrow(inner_join(economy_exports_total, economy_jobs_total, by = join_by(year)))
nrow(left_join(economy_exports_total, economy_jobs_total, by = join_by(year)))
nrow(right_join(economy_exports_total, economy_jobs_total, by = join_by(year)))
nrow(full_join(economy_exports_total, economy_jobs_total, by = join_by(year)))


## -----------------------------------------------------------------------------
#| label: putting-it-together-samoas
hs_names <- tribble(
  ~commodity, ~description,
  "HS_03", "Fish and crustaceans",
  "HS_04", "Dairy, eggs and honey",
  "HS_07", "Vegetables, roots and tubers",
  "HS_08", "Fruit and nuts",
  "HS_15", "Animal and vegetable fats and oils",
  "HS_20", "Preparations of vegetables and fruit",
  "HS_22", "Beverages",
  "HS_27", "Mineral fuels and oils",
  "HS_72", "Iron and steel",
  "HS_85", "Electrical machinery and equipment")

economy_exports |>
  filter(year == "2024", commodity != "_T", commodity != "HS") |>
  slice_max(value, n = 10) |>
  left_join(hs_names, by = join_by(commodity))


## -----------------------------------------------------------------------------
#| label: managing-categorical-variables-plots
#| output-location: column
#| fig-width: 7
#| fig-height: 5
#| fig-alt: "Box plots of dengue incidence per 100,000 on a log scale for each country, from 1990 to 2023, with countries ordered by their median incidence."
disease_clean |>
  filter(measure == "Incidence",
         disease == "Dengue") |>
  mutate(country = fct_reorder(country, val,
                               .fun = median)) |>
  ggplot(aes(x = val, y = country)) +
  geom_boxplot() +
  scale_x_log10(
    labels = scales::label_number()) +
  labs(x = "Incidence per 100,000 (log scale)",
       y = NULL, title = "Dengue, 1990-2023")


## -----------------------------------------------------------------------------
#| label: managing-categorical-variables-tables
disease_10yr <- disease_clean |>
  filter(measure == "Incidence", year >= 2014) |>
  group_by(country, disease) |>
  summarise(mean_rate = mean(val), .groups = "drop") |>
  pivot_wider(names_from = disease,
              values_from = mean_rate)

disease_10yr |>
  mutate(country = fct_reorder(country, Dengue,
                               .desc = TRUE)) |>
  arrange(country)


## -----------------------------------------------------------------------------
#| label: managing-categorical-variables-tables-2
# Put Samoa first
disease_10yr |>
  mutate(country = fct_relevel(country, "Samoa")) |>
  arrange(country)


## -----------------------------------------------------------------------------
#| label: managing-categorical-variables-tables-3
# The order is stored in the levels
disease_10yr |>
  mutate(country = fct_relevel(country, "Samoa")) |>
  pull(country) |>
  levels()


## -----------------------------------------------------------------------------
#| label: handling-missing-values
#| fig-width: 7
#| fig-height: 5.5
#| fig-alt: "vis_miss plot of the 26 columns of the climate change data, with 12 columns shown as entirely missing, including Time, Observation value, OBS_STATUS, ERROR_TYPE and OBS_COMMENT."
crop_yield_raw <- read_csv(here::here("data", "spc-climate-change.csv"))
vis_miss(crop_yield_raw) +
  theme(plot.margin = margin(r = 50), 
        axis.text.x = element_text(angle = 90))


## -----------------------------------------------------------------------------
#| label: remove-what-is-empty
crop_yield <- crop_yield_raw |>
  select(where(\(x) !all(is.na(x)))) |>
  select(country =
           `Pacific Island Countries and territories`,
         year = TIME_PERIOD,
         yield = OBS_VALUE)
n_miss(crop_yield)


## -----------------------------------------------------------------------------
#| label: remove-what-is-empty-2
crop_yield |>
  count(country) |>
  arrange(n) |>
  head(4)


## -----------------------------------------------------------------------------
#| label: implicit-missing-values-complete
crop_yield_full <- crop_yield |>
  complete(country, year)
nrow(crop_yield)
nrow(crop_yield_full)
miss_var_summary(crop_yield_full)


## -----------------------------------------------------------------------------
#| label: implicit-missing-values-complete-2
#| fig-width: 10
#| fig-height: 4.5
#| out-width: 80%
#| fig-alt: "Heatmap of the percentage of missing values in yield and year for each country. Yield is about 47% missing for the Marshall Islands and for Micronesia, and complete for every other country."
gg_miss_fct(crop_yield_full, fct = country)


## -----------------------------------------------------------------------------
#| label: missing-values-plot
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 90%
#| fig-alt: "Crop yield by year for the Marshall Islands, Micronesia and Samoa. Missing years before 1991 for the Marshall Islands and Micronesia are drawn as points below the axis. Micronesia's first three values are far higher than all its later values."
crop_yield_full |>
  filter(country %in% c("Samoa", "Marshall Islands",
                        "Micronesia, Federated State of")) |>
  ggplot(aes(x = year, y = yield)) +
  geom_miss_point() +
  facet_wrap(~country) +
  labs(x = "Year", y = "Crop yield (kg per hectare)", colour = NULL)


## -----------------------------------------------------------------------------
#| label: dates-times
economy_jobs |>
  count(freq, period) |>
  slice(c(1:2, 8:10))


## -----------------------------------------------------------------------------
#| label: dates-times-2
#| warning: true
yq(c("2018-Q2", "2019"))


## -----------------------------------------------------------------------------
#| label: parsing-quarters-yq
economy_jobs_q <- economy_jobs |>
  filter(freq == "Q") |>
  mutate(date = yq(period),
         year = year(date),
         quarter = quarter(date))
economy_jobs_q |> filter(industry == "_T")


## -----------------------------------------------------------------------------
#| label: plotting-over-time
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 90%
#| fig-alt: "Line plot of the number of people employed in Samoa each quarter, from 2018 to early 2026, in thousands. Employment is flat at about 24,000 to 24,600 until 2022, then rises to about 28,000 by the end of 2025."
economy_jobs_q |>
  filter(industry == "_T") |>
  ggplot(aes(x = date, y = employed)) +
  geom_line() +
  geom_point() +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_number(scale = 1/1000)) +
  labs(x = NULL, y = "People employed ('000)",
       title = "Employment in Samoa, by quarter")


## -----------------------------------------------------------------------------
#| label: plotting-over-time-smooth
#| fig-width: 12
#| fig-height: 4.5
#| out-width: 90%
#| fig-alt: "Points showing the number of people employed in Samoa each quarter, from 2018 to early 2026, in thousands, with a loess smooth. The smooth is flat at about 24,500 until 2022, then rises steadily to about 28,000."
economy_jobs_q |>
  filter(industry == "_T") |>
  ggplot(aes(x = date, y = employed)) +
  geom_point() +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_number(scale = 1/1000)) +
  labs(x = NULL, y = "People employed ('000)",
       title = "Employment in Samoa, by quarter, with a loess smooth")


## -----------------------------------------------------------------------------
#| label: quarters-years
economy_jobs_q |>
  filter(industry == "_T") |>
  group_by(year) |>
  summarise(mean_of_quarters = mean(employed),
            n_quarters = n()) |>
  left_join(economy_jobs |>
              filter(freq == "A", industry == "_T") |>
              transmute(year = as.numeric(period), annual = employed),
            by = join_by(year))


## -----------------------------------------------------------------------------
#| label: date-arithmetic-change-year
economy_wages_q <- economy_wages |>
  filter(freq == "Q") |>
  mutate(date = yq(period))

economy_wages_change <- economy_wages_q |>
  left_join(
    economy_wages_q |>
      transmute(industry,
                date = date + years(1),
                last_year = wage_index),
    by = join_by(industry, date)) |>
  mutate(change = 100 * (wage_index / last_year - 1))

economy_wages_change |>
  filter(industry == "_T") |>
  select(period, wage_index, last_year, change) |>
  slice(3:7)


## -----------------------------------------------------------------------------
#| label: date-arithmetic-change-year-2
#| fig-width: 12
#| fig-height: 5
#| out-width: 90%
#| fig-alt: "Percentage change in the wage index from a year earlier, 2019 to 2026, in four panels: accommodation, all industries, public administration, and wholesale and retail trade. Accommodation swings between about -15% and 80%, peaking in 2023. The other three are close to zero until 2024, then rise sharply in 2025, with public administration more than doubling."
economy_wages_change |>
  filter(industry %in% c("_T", "O", "G", "I55"),
         !is.na(change)) |>
  mutate(industry = case_when(
    industry == "_T" ~ "All industries",
    industry == "O" ~ "Public administration",
    industry == "G" ~ "Wholesale and retail",
    industry == "I55" ~ "Accommodation")) |>
  ggplot(aes(x = date, y = change)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line() +
  facet_wrap(~industry, nrow = 1) +
  labs(x = NULL, y = "% change from a year earlier",
       title = "Wage index")


## -----------------------------------------------------------------------------
#| label: time-zones-day-samoa
start <- ymd_hm("2011-12-29 22:00",
                tz = "Pacific/Apia")
start + hours(0:3)


## -----------------------------------------------------------------------------
#| label: time-zones-day-samoa-2
start + dhours(0:3)


## -----------------------------------------------------------------------------
#| label: mixed-frequencies-mixtime
economy_jobs_annual <- economy_jobs |>
  filter(freq == "A") |>
  mutate(time = mixtime::year(
    make_date(as.integer(period))))
economy_jobs_quarterly <- economy_jobs |>
  filter(freq == "Q") |>
  mutate(time = mixtime::yearquarter(yq(period)))

economy_jobs_mt <- bind_rows(economy_jobs_annual, economy_jobs_quarterly)
economy_jobs_mt |>
  filter(industry == "_T") |>
  select(freq, period, time) |>
  slice(c(1:3, 8:10))


## -----------------------------------------------------------------------------
#| label: exercise-1-read-check
#| eval: false
# inat <- read_csv(here::here("data", "samoa-inat.csv"))
# dim(inat)
# miss_var_summary(inat)
# inat |> count(kingdom, sort = TRUE)
# inat |> count(year) |> arrange(desc(year))


## -----------------------------------------------------------------------------
#| label: exercise-2-dont-trust
#| eval: false
# rugby <- read_csv(here::here("data", "samoa-rugby.csv"))
# rugby |>
#   mutate(games_ok = won + lost + drawn == played,
#          pct_ok = abs(100 * won / played - win_pct) < 0.01,
#          diff_ok = `for` - aga == diff) |>
#   filter(!games_ok | !pct_ok | !diff_ok) |>
#   select(opponent, played, won, `for`, aga, diff)


## -----------------------------------------------------------------------------
#| label: exercise-3-long-wide
#| eval: false
# crop_yield <- read_csv(here::here("data", "spc-climate-change.csv")) |>
#   select(country = `Pacific Island Countries and territories`,
#          year = TIME_PERIOD, yield = OBS_VALUE)
# crop_wide <- crop_yield |>
#   filter(country %in% c("Samoa", "Tonga", "Fiji"),
#          year >= 2018) |>
#   pivot_wider(names_from = year, values_from = yield)
# crop_wide
# crop_wide |>
#   pivot_longer(-country, names_to = "year",
#                values_to = "yield")


## -----------------------------------------------------------------------------
#| label: exercise-4-order-categories
#| eval: false
# inat |>
#   filter(!is.na(class)) |>
#   mutate(class = class |>
#            fct_lump_n(n = 10) |>
#            fct_infreq() |>
#            fct_rev()) |>
#   ggplot(aes(y = class)) +
#   geom_bar()
# 
# rugby |>
#   filter(played >= 5) |>
#   mutate(opponent = fct_reorder(opponent, win_pct)) |>
#   ggplot(aes(x = win_pct, y = opponent)) +
#   geom_point()


## -----------------------------------------------------------------------------
#| label: exercise-5-join-two
#| eval: false
# disease <- read_csv(here::here("data", "dengue-zika-typhoid.csv"))
# dengue <- disease |>
#   filter(cause_name == "Dengue",
#          measure_name == "Incidence") |>
#   group_by(country = location_name, year) |>
#   summarise(dengue = mean(val), .groups = "drop")
# dengue_crop <- dengue |>
#   left_join(crop_yield, by = join_by(country, year))
# dengue |> anti_join(crop_yield, by = join_by(country)) |>
#   distinct(country)
# crop_yield |> anti_join(dengue, by = join_by(country)) |>
#   distinct(country)


## -----------------------------------------------------------------------------
#| label: exercise-6-working-time
#| eval: false
# inat |>
#   mutate(month = month(eventDate, label = TRUE)) |>
#   count(month)
# inat |>
#   count(hour = hour(eventDate))
# inat |>
#   filter(format(eventDate, "%H:%M:%S") == "00:00:00") |>
#   count()
# inat |>
#   mutate(apia = with_tz(eventDate, "Pacific/Apia")) |>
#   count(hour = hour(apia))

