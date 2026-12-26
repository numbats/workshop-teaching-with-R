# Packages used across the workshop. Each day's slides source this file.
# Load only the packages that the slides use; add to this list as new
# content is written.

# Used now (Days 1, 2 and 3)
library("readr")     # read_csv()
library("dplyr")     # select(), filter(), mutate(), summarise(), *_join(), tribble()
library("tidyr")     # pivot_longer(), pivot_wider()
library("ggplot2")   # plots, and the theme in chunk_options_and_themes.R
library("forcats")   # fct_reorder(), fct_relevel()
library("gt")        # tables for presentation (Day 3)
library("naniar")    # vis_miss(), miss_var_summary(), geom_miss_point()
library("lubridate") # yq(), year(), quarter(), years(), time zones
library("tsibble")   # as_tsibble(), yearquarter(), fill_gaps() (Day 2)
library("purrr")     # map_int() and friends (Day 2)
library("S7")        # new_class(), new_generic(), method() (Day 2)
library("validate")  # validator(), confront(), violating() (Day 2)
library("colorspace") # scale_*_continuous_sequential() and friends (Day 3)
library("patchwork")  # arranging plots with + and / (Day 3)
library("sf")         # maps: geom_sf(), st_shift_longitude() (Day 3)
# Also needed, but called with pkg:: rather than loaded:
#   scales (scales::label_number()), knitr (chunk options),
#   readxl (readxl::read_excel()), DBI and duckdb (DBI::dbConnect(duckdb::duckdb())),
#   dbplyr (used by tbl() on a database connection),
#   mixtime (mixtime::year(), mixtime::yearquarter()). Don't load mixtime with
#   library(): its year(), years() and hours() clash with lubridate's.

# Planned for later days: load each here once a day's slides use it
# library("stringr")
# library("ggbeeswarm")
# library("lvplot")
# library("sf")
# library("broom")
# library("tidymodels")
# library("patchwork")
# library("colorspace")
# library("plotly")

library("conflicted")
conflicts_prefer(dplyr::filter)
conflicts_prefer(dplyr::lag)
