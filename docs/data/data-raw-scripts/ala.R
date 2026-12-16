library(galah)
#galah_config(atlas = "GBIF",
#             email = "YOUR EMAIL",
#             username = "YOUR GBIF USERNAME",
#             password = "YOUR PASSWORD")  # GBIF account
# Don't put this information on GitHub!

# How many records, and from which sources?
galah_call() |>
  filter(country == "WS") |>
  group_by(datasetName) |>
  count() |>
  collect()

# Just the iNaturalist research-grade records
samoa_inat <- galah_call() |>
  filter(country == "WS",
         datasetKey == "50c9509d-22c7-4a22-a47d-8c48425ef4a7") |>
  collect()

# Just the iNaturalist research-grade records
samoa_inat <- galah_call() |>
  filter(country == "WS",
         datasetKey == "50c9509d-22c7-4a22-a47d-8c48425ef4a7") |>
  collect()

write_csv(samoa_inat, file = "data/samoa-inat.csv")